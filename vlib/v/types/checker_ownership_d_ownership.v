module types

import os
import strconv
import time
import v.flat
import v.gen.c.naming
import v.util
import v.vmod

const ownership_source_iclone = flat.source_type_id('IClone')
const ownership_source_ierror = flat.source_type_id('IError')
const ownership_source_builtin_ierror = flat.source_type_id('builtin.IError')
const ownership_source_error = flat.source_type_id('Error')
const ownership_source_message_error = flat.source_type_id('MessageError')
const ownership_source_builtin_error = flat.source_type_id('builtin.Error')
const ownership_source_builtin_message_error = flat.source_type_id('builtin.MessageError')
const ownership_source_arc = flat.source_type_id('Arc')
const ownership_source_owned = flat.source_type_id('Owned')
const ownership_source_copy = flat.source_type_id('Copy')
const ownership_source_drop = flat.source_type_id('Drop')

// ownership_prescan_max_rounds bounds each ownership fixed point, so that a
// regression in path composition fails as a diagnostic instead of hanging the
// compiler. Without it the only bound on returned-parameter paths lived in a test
// assertion, while these two worklists were uncapped.
//
// An acyclic call chain can propagate one function per round in the opposite
// direction to the scan. Allow a round per function and one to observe stability,
// with at least 64 rounds for smaller programs and recursive fixed points.
fn ownership_prescan_max_rounds(item_count int) int {
	return if item_count < 64 { 64 } else { item_count + 1 }
}

enum OwnershipBorrowedProjectionAction {
	not_borrowed
	owned_value
	string_view
	clone_value
	reject_copy
}

struct MovedVar {
	moved_to      string
	move_pos      flat.NodeId
	is_fn_call    bool
	suggest_clone bool = true
	fn_name       string
	type_name     u32 = flat.source_type_string
}

struct BorrowInfo {
	borrower string
	pos      flat.NodeId
	is_mut   bool
}

struct OwnershipBorrowConflict {
	name   string
	borrow BorrowInfo
}

struct OwnershipMovedConflict {
	name string
	info MovedVar
}

enum OwnershipAssocRelease {
	keep
	immediate
	delayed
	local_alias
}

// OwnershipAssocBaseMove is a struct update base that moved the owner `name`.
struct OwnershipAssocBaseMove {
	replaced map[string]bool
	name     string
	base_id  flat.NodeId
}

struct OwnershipBorrowerSnapshot {
	var_name string
	borrow   BorrowInfo
}

struct OwnershipKeySnapshot {
	name      string
	had_owned bool
	owned_pos flat.NodeId
	had_type  bool
	type_name u32
	had_moved bool
	moved     MovedVar
}

struct OwnershipReturnParamSlot {
	param_idx int
	slot_idx  int
}

struct OwnershipReturnDescendant {
	slot_idx  int
	suffix    string
	type_name u32
}

struct OwnershipReturnParamDescendant {
	param_idx     int
	slot_idx      int
	source_suffix string
	target_suffix string
	// source_is_prefix marks a source widened at a call cycle: the result aliases storage at
	// or below `source_suffix`, but not a known exact path. See
	// `ownership_return_param_call_source`.
	source_is_prefix bool
	// via lists the functions that composed `source_suffix`, starting with the one whose
	// return expression named it, so that composing it again in one of them detects a cycle.
	via []string
}

struct OwnershipReturnParamArg {
	arg_id        flat.NodeId
	source_suffix string
}

struct OwnershipCallProjection {
	call_id flat.NodeId
	suffix  string
}

struct OwnershipConditionalMoveSource {
	source        string
	target_suffix string
}

struct OwnershipArrayShiftEntry {
	old_name  string
	new_name  string
	had_owned bool
	owned_pos flat.NodeId
	had_type  bool
	type_name u32
	had_moved bool
	moved     MovedVar
}

struct OwnershipParamDescendant {
	param_idx int
	suffix    string
	type_name u32
}

struct OwnershipCaptureBinding {
	name      string
	type_name u32
	pos       flat.NodeId
}

// OwnershipDropEntry identifies one still-owned local whose concrete type
// implements Drop, or an optional/result wrapper whose payload does. Code
// generators consume these snapshots at lexical and function exits.
pub struct OwnershipDropEntry {
pub:
	assoc_guard      int
	assoc_value      int
	map_fallback     int
	name             string
	type_name        u32
	optional_wrapper bool
	// moved_paths lists projections of `name` (such as `.field`) that were moved out
	// before the drop. Strict ownership releases only the rest of the aggregate.
	moved_paths []string
	// escaped_paths lists projections of an owning struct or array local that the body
	// uses as values; see ownership_scan_projection_escapes. Their storage is not released.
	escaped_paths []string
}

struct OwnershipDropCandidate {
	name string
	pos  int
}

struct OwnershipDropTarget {
	type_name        u32
	optional_wrapper bool
	// local_aggregate marks the strict-ownership cleanup of an owning struct or array local.
	local_aggregate bool
}

struct OwnershipMethodValueReceiverResult {
	consumed    bool
	borrow_name string
}

struct OwnershipFnScanItem {
	idx      int
	range_lo int
	file     string
	module   string
	name     string
}

struct OwnershipFrame {
	cur_fn          string
	owned_vars      map[string]flat.NodeId
	owned_var_types flat.TypeTextBindings
	moved_vars      map[string]MovedVar
	borrowed_vars   map[string][]BorrowInfo
	array_lengths   map[string]int
	fn_value_vars   map[string]string
	pointer_aliases map[string]string
	scope_frames    []OwnershipScopeFrame
	path_active     bool
}

struct OwnershipBranchGroup {
mut:
	base          OwnershipFrame
	branches      []OwnershipFrame
	continues     []OwnershipFrame
	saw_else      bool
	is_loop       bool
	value_context bool
	label         string
}

struct OwnershipNameSnapshot {
	had_owned         bool
	owned_pos         flat.NodeId
	had_type          bool
	type_name         u32
	had_moved         bool
	moved             MovedVar
	borrows           []OwnershipBorrowerSnapshot
	children          []OwnershipKeySnapshot
	had_fn            bool
	fn_name           string
	had_pointer_alias bool
	pointer_alias     string
}

struct OwnershipScopeFrame {
mut:
	cur_fn      string
	is_fn_scope bool
	names       map[string]OwnershipNameSnapshot
	// names_shared marks a `names` map that another frame (a branch or function
	// snapshot, or the live frame it was taken from) may alias; a writer copies it
	// first (own_scope_frame_names). Snapshots are never written.
	names_shared bool
	decl_order   []string
	defer_stmts  []flat.NodeId
	scope_id     flat.NodeId = flat.NodeId(-1)
}

// OwnershipLexicalScope identifies one use of a pooled scope.
struct OwnershipLexicalScope {
	scope    &Scope = unsafe { nil }
	lifetime int
}

struct OwnershipState {
mut:
	// defer_lexical_scopes lists the scopes around each registered `defer`, innermost first.
	defer_lexical_scopes map[int][]OwnershipLexicalScope
	// Completed before lowering and shared read-only by code generation forks.
	temporary_summaries       map[int]OwnershipTemporarySummary
	temporary_generic_results map[u64]bool
	temporaries_ready         bool
	buffer_proof              bool // see OwnershipParameterProof.buffer_borrowed
	fresh_error_decls         map[int]bool
	fresh_errors_ready        bool
	drop_frees_own_fields     map[u32]bool
	owned_vars                map[string]flat.NodeId
	owned_var_types           flat.TypeTextBindings
	moved_vars                map[string]MovedVar
	borrowed_vars             map[string][]BorrowInfo
	thread_borrows            map[string][]ThreadHandleBorrow
	thread_handles            map[string]flat.NodeId
	ownership_fns             map[string]bool
	fresh_array_returns       map[string]bool // function and source file -> all returns are fresh arrays/maps
	fresh_string_returns      map[string]bool // function -> all returns are new strings or literals
	// option_string_returns holds the functions whose returns are all new strings only when the
	// `?string` calls count as well, or the calls that the prescan cannot type yet, such as the
	// method call in `return e.inner()`. Their results are owned by a local that passes
	// ownership_option_string_uses_are_safe. Everywhere else they are borrowed.
	option_string_returns            map[string]bool
	fresh_string_prescan_fn          string    // function whose string returns are being prescanned
	fresh_string_prescan_node        flat.Node // declaration of fresh_string_prescan_fn
	return_prescan_decl              int       // top-level declaration whose returns are being prescanned
	ownership_fn_params              map[string]bool
	ownership_fn_returns_param       map[string][]int
	ownership_fn_array_headers       map[string][]int
	ownership_fn_return_params       map[string][]OwnershipReturnParamSlot
	ownership_fn_return_slots        map[string][]int
	ownership_fn_return_descs        map[string][]OwnershipReturnDescendant
	ownership_fn_return_param_descs  map[string][]OwnershipReturnParamDescendant
	ownership_fn_return_fn_values    map[string]string
	ownership_fn_literal_ret_types   map[string]Type
	ownership_fn_literal_param_types map[string][]Type
	ownership_fn_param_mut           map[string][]bool
	// Checker forks read collected parameter flags from their parent and keep
	// registrations for function literals in their own map.
	ownership_fn_param_mut_base &OwnershipState = unsafe { nil }
	// shared_summaries marks, one bit per map (see ownership_summary_maps), the
	// program-wide summary maps (function, struct and global facts) of a fork that
	// still alias its parent's. Writers call own_summaries or own_summary_maps
	// first; the parent stays suspended while such a fork is alive.
	shared_summaries u32
	// fns_added and fn_params_added list, in the order they were set, the keys that
	// this state set in its copies of ownership_fns and ownership_fn_params, from the
	// copy on (own_summary_maps; fns_logged and fn_params_logged). A merge reads them
	// instead of the whole maps.
	fns_logged       bool
	fns_added        []string
	fn_params_logged bool
	fn_params_added  []string
	// list_keys_logged has the bits (ownership_summary_*) of the per-function list
	// maps that this state copied, and list_keys_added the keys it then wrote in
	// them, in order: as fns_added for those maps.
	list_keys_logged u32
	list_keys_added  []OwnershipSummaryListKey
	// drop_records_shared marks an observation fork whose per-function drop records
	// (the drop_at_* lists and their counters) still alias its parent's. Writers
	// call own_drop_records first.
	drop_records_shared            bool
	ownership_fn_param_descs       map[string][]OwnershipParamDescendant
	ownership_fn_param_desc_count  int
	owned_structs                  map[u32]bool
	copy_structs                   map[u32]bool
	drop_structs                   map[u32]bool
	drop_requirements              map[string]map[u64]bool
	drop_at_fn_exit                map[string][]OwnershipDropEntry
	drop_at_returns                map[string][]OwnershipDropEntry
	drop_at_return_nodes           map[string][]OwnershipDropEntry
	sum_return_local_sources       map[string][]OwnershipDropEntry
	sum_value_transfer_sources     map[int]string
	sum_move_reads                 map[int]bool
	assoc_guards                   map[int]int
	assoc_move_reads               map[int]OwnershipAssocRelease
	moved_assoc_base_owners        map[string][]OwnershipAssocBaseMove
	sum_outer_store_local_sources  map[string][]OwnershipDropEntry
	sum_local_heap_sources         map[string][]OwnershipDropEntry
	sum_promoted_local_bindings    map[string]bool
	drop_at_propagations           map[string][]OwnershipDropEntry
	drop_at_loop_controls          map[string][]OwnershipDropEntry
	drop_at_loop_iterations        map[string][]OwnershipDropEntry
	drop_at_scope_exit             map[string][]OwnershipDropEntry
	drop_return_counts             map[string]int
	drop_propagation_counts        map[string]int
	drop_loop_control_counts       map[string]int
	drop_loop_iteration_counts     map[string]int
	drop_scope_counts              map[string]int
	or_body_scope_slots            map[int]int
	drop_type_names                map[u32]bool
	value_receiver_methods         map[string]bool
	owned_globals                  flat.TypeTextBindings
	array_lengths                  map[string]int
	ownership_fn_value_vars        map[string]string
	cur_fn                         string
	frames                         []OwnershipFrame
	branch_groups                  []OwnershipBranchGroup
	pending_value_branch_groups    []OwnershipBranchGroup
	conditional_result_root        flat.NodeId = flat.empty_node
	pending_loop_label             string
	deferred_aggregate_consumption map[int]int
	index_move_reads               map[int]bool
	owned_sum_drop_reads           map[int]bool
	receiver_alias_clone_reads     map[int]bool
	borrowed_projection_actions    map[int]OwnershipBorrowedProjectionAction
	// autofree_checked_args records, per string argument of a generic or a variadic parameter
	// and per string in a named argument, the declaration and the index of the parameter that
	// ownership_prepare_temporaries checks.
	autofree_checked_args map[int]OwnershipCheckedArg
	// literal_sharing_args holds the string locals and parameters that are copied because a call
	// stores them. The copy shares string literals: a generic callee can return a stored string
	// and then free its slot, which is safe for a literal but not for a copy of it.
	literal_sharing_args map[int]bool
	// field_drop_assigns maps each assignment to a field that the ownership analysis saw to
	// the type of the field, a struct with its own destructor. The bodies of generic functions
	// are not analyzed.
	field_drop_assigns map[int]u32
	// field_drop_types has the types whose field assignments may drop the previous value (see
	// ownership_prepare_field_drops).
	field_drop_types map[u32]bool
	// owned_swaps has the first target of each assignment that only permutes locals which own
	// their values (see ownership_prepare_swaps).
	owned_swaps map[int]bool
	// append_element_move_sources records, per append RHS node, the source
	// storage whose elements the append moved into the destination. Lowering
	// empties that source so its cleanup cannot release the transferred elements.
	append_element_move_sources  map[int]string
	multi_return_owned_slots     map[u64]bool
	multi_return_clone_slots     map[u64]bool
	pointer_index_aliases        map[string]string
	borrowed_storage_clone_reads map[int]bool
	guard_move_reads             map[int]bool
	guard_call_slots             map[int]OwnershipGuardCallSlots
	map_fallbacks                map[int]int
	skip_drop_before_assign      map[int]bool
	autofree_guard_sources       map[string]string
	closure_captures             map[string]bool
	autofree_unsafe_aliases      map[string]bool
	autofree_static_locals       map[string]bool
	scope_frames                 []OwnershipScopeFrame
	suppressed_checks            int
	path_active                  bool
	// borrowed_branch_depth counts the conditionals being collected whose branches only
	// borrow names or yield literals (see ownership_conditional_branches_only_borrow).
	borrowed_branch_depth int
	// copied_conditional_result is set while collecting a conditional whose result the
	// caller frees, so a branch that yields a borrowed name gives the result a copy.
	copied_conditional_result bool
	// leaked_strings holds the string locals, as `function\x01name`, that do not own the new
	// string of an option_string_returns call. A container that stores one gets a copy.
	leaked_strings map[string]bool
	// option_strings_owned is set while option_string_returns counts as fresh_string_returns.
	option_strings_owned bool
	// unwrapped_call_id is the call whose `!`/`?`/`or { }` unwrapped success value is being
	// collected as a local's value, or -1.
	unwrapped_call_id flat.NodeId = -1
	// library_body_depth counts the function bodies being checked inside a standard library
	// function, which keeps V's value semantics (see ownership_file_keeps_value_semantics).
	library_body_depth int
	library_files      map[string]bool // file name -> keeps value semantics
	// value_semantics_files caches ownership_file_in_value_semantics_module by file name,
	// and value_semantics_roots its manifest lookups by v.mod root.
	value_semantics_files map[string]bool
	value_semantics_roots map[string]bool
	library_file_ids      map[int]bool // source file ids of checked value-semantics bodies
	// prescan_map_returns tracks the returns of the -autofree map function being prescanned.
	prescan_map_returns OwnershipPrescanMapReturns
	prescan_map_locals  []string // map locals returned by the function being prescanned
	// prescan_return_expr marks return expressions whose clone results count as owned
	// under -ownership, without changing parameter ownership inference.
	prescan_return_expr bool
	// projection_escape_fn and projection_escapes cache ownership_scan_projection_escapes
	// for the function being checked.
	projection_escape_fn int = -1
	projection_escapes   OwnershipEscapeScan
}

// OwnershipEscapeScan holds the projections that a function body uses as values. Uses of
// a local declared by `name := ...` are keyed by `<declaration ident id>\x01<name>`, so
// same-named locals of sibling blocks stay apart; other bindings are keyed by name.
struct OwnershipEscapeScan {
mut:
	escapes  map[string][]string
	decl_ids map[string][]int
	visible  map[string]int
	undo     []OwnershipEscapeScanUndo
}

struct OwnershipEscapeScanUndo {
	name string
	prev int
	had  bool
}

fn ownership_clone_name_snapshots(names map[string]OwnershipNameSnapshot) map[string]OwnershipNameSnapshot {
	mut cloned := map[string]OwnershipNameSnapshot{}
	for name, snap in names {
		cloned[name] = OwnershipNameSnapshot{
			had_owned:         snap.had_owned
			owned_pos:         snap.owned_pos
			had_type:          snap.had_type
			type_name:         snap.type_name
			had_moved:         snap.had_moved
			moved:             snap.moved
			borrows:           snap.borrows.clone()
			children:          snap.children.clone()
			had_fn:            snap.had_fn
			fn_name:           snap.fn_name
			had_pointer_alias: snap.had_pointer_alias
			pointer_alias:     snap.pointer_alias
		}
	}
	return cloned
}

// ownership_share_scope_frames is ownership_clone_scope_frames for a snapshot of
// the live `frames`: both keep reading the same `names` maps until one of them
// writes its own (own_scope_frame_names).
fn ownership_share_scope_frames(mut frames []OwnershipScopeFrame) []OwnershipScopeFrame {
	for mut frame in frames {
		frame.names_shared = true
	}
	return ownership_alias_scope_frames(frames)
}

// ownership_alias_scope_frames is ownership_clone_scope_frames for a snapshot
// that no one writes: the copies alias its `names` maps (names_shared).
fn ownership_alias_scope_frames(frames []OwnershipScopeFrame) []OwnershipScopeFrame {
	mut aliased := []OwnershipScopeFrame{cap: frames.len}
	for frame in frames {
		aliased << OwnershipScopeFrame{
			cur_fn:       frame.cur_fn
			is_fn_scope:  frame.is_fn_scope
			names:        frame.names
			names_shared: true
			decl_order:   frame.decl_order.clone()
			defer_stmts:  frame.defer_stmts.clone()
			scope_id:     frame.scope_id
		}
	}
	return aliased
}

// own_scope_frame_names gives the live scope frame `idx` a private `names` map
// before it is written.
fn (mut st OwnershipState) own_scope_frame_names(idx int) {
	if st.scope_frames[idx].names_shared {
		st.scope_frames[idx].names = ownership_clone_name_snapshots(st.scope_frames[idx].names)
		st.scope_frames[idx].names_shared = false
	}
}

fn ownership_clone_scope_frames(frames []OwnershipScopeFrame) []OwnershipScopeFrame {
	mut cloned := []OwnershipScopeFrame{cap: frames.len}
	for frame in frames {
		cloned << OwnershipScopeFrame{
			cur_fn:      frame.cur_fn
			is_fn_scope: frame.is_fn_scope
			names:       ownership_clone_name_snapshots(frame.names)
			decl_order:  frame.decl_order.clone()
			defer_stmts: frame.defer_stmts.clone()
			scope_id:    frame.scope_id
		}
	}
	return cloned
}

fn new_ownership_state() &OwnershipState {
	return &OwnershipState{
		owned_vars:                       map[string]flat.NodeId{}
		owned_var_types:                  flat.TypeTextBindings{}
		moved_vars:                       map[string]MovedVar{}
		borrowed_vars:                    map[string][]BorrowInfo{}
		thread_borrows:                   map[string][]ThreadHandleBorrow{}
		thread_handles:                   map[string]flat.NodeId{}
		ownership_fns:                    map[string]bool{}
		fresh_array_returns:              map[string]bool{}
		fresh_string_returns:             map[string]bool{}
		option_string_returns:            map[string]bool{}
		ownership_fn_params:              map[string]bool{}
		ownership_fn_returns_param:       map[string][]int{}
		ownership_fn_array_headers:       map[string][]int{}
		ownership_fn_return_params:       map[string][]OwnershipReturnParamSlot{}
		ownership_fn_return_slots:        map[string][]int{}
		ownership_fn_return_descs:        map[string][]OwnershipReturnDescendant{}
		ownership_fn_return_param_descs:  map[string][]OwnershipReturnParamDescendant{}
		ownership_fn_return_fn_values:    map[string]string{}
		ownership_fn_literal_ret_types:   map[string]Type{}
		ownership_fn_literal_param_types: map[string][]Type{}
		ownership_fn_param_mut:           map[string][]bool{}
		ownership_fn_param_descs:         map[string][]OwnershipParamDescendant{}
		ownership_fn_param_desc_count:    0
		owned_structs:                    map[u32]bool{}
		copy_structs:                     map[u32]bool{}
		drop_structs:                     map[u32]bool{}
		drop_requirements:                map[string]map[u64]bool{}
		drop_at_fn_exit:                  map[string][]OwnershipDropEntry{}
		drop_at_returns:                  map[string][]OwnershipDropEntry{}
		drop_at_return_nodes:             map[string][]OwnershipDropEntry{}
		sum_return_local_sources:         map[string][]OwnershipDropEntry{}
		sum_value_transfer_sources:       map[int]string{}
		sum_move_reads:                   map[int]bool{}
		assoc_move_reads:                 map[int]OwnershipAssocRelease{}
		moved_assoc_base_owners:          map[string][]OwnershipAssocBaseMove{}
		sum_outer_store_local_sources:    map[string][]OwnershipDropEntry{}
		sum_local_heap_sources:           map[string][]OwnershipDropEntry{}
		sum_promoted_local_bindings:      map[string]bool{}
		drop_at_propagations:             map[string][]OwnershipDropEntry{}
		drop_at_loop_controls:            map[string][]OwnershipDropEntry{}
		drop_at_loop_iterations:          map[string][]OwnershipDropEntry{}
		drop_at_scope_exit:               map[string][]OwnershipDropEntry{}
		drop_return_counts:               map[string]int{}
		drop_propagation_counts:          map[string]int{}
		drop_loop_control_counts:         map[string]int{}
		drop_loop_iteration_counts:       map[string]int{}
		drop_scope_counts:                map[string]int{}
		or_body_scope_slots:              map[int]int{}
		drop_type_names:                  map[u32]bool{}
		field_drop_assigns:               map[int]u32{}
		value_receiver_methods:           map[string]bool{}
		owned_globals:                    flat.TypeTextBindings{}
		array_lengths:                    map[string]int{}
		ownership_fn_value_vars:          map[string]string{}
		frames:                           []OwnershipFrame{}
		branch_groups:                    []OwnershipBranchGroup{}
		pending_value_branch_groups:      []OwnershipBranchGroup{}
		pending_loop_label:               ''
		deferred_aggregate_consumption:   map[int]int{}
		index_move_reads:                 map[int]bool{}
		owned_sum_drop_reads:             map[int]bool{}
		receiver_alias_clone_reads:       map[int]bool{}
		borrowed_projection_actions:      map[int]OwnershipBorrowedProjectionAction{}
		autofree_checked_args:            map[int]OwnershipCheckedArg{}
		literal_sharing_args:             map[int]bool{}
		append_element_move_sources:      map[int]string{}
		multi_return_owned_slots:         map[u64]bool{}
		multi_return_clone_slots:         map[u64]bool{}
		pointer_index_aliases:            map[string]string{}
		borrowed_storage_clone_reads:     map[int]bool{}
		guard_move_reads:                 map[int]bool{}
		guard_call_slots:                 map[int]OwnershipGuardCallSlots{}
		map_fallbacks:                    map[int]int{}
		skip_drop_before_assign:          map[int]bool{}
		scope_frames:                     []OwnershipScopeFrame{}
		suppressed_checks:                0
		path_active:                      true
	}
}

// OwnershipPrescanMapReturns tracks the returns of the map function being prescanned.
enum OwnershipPrescanMapReturns {
	not_tracked // the function does not return a map
	no_return   // no return has been seen yet
	all_fresh   // every return seen so far gives the caller a new map
	not_fresh   // a return can give the caller storage that someone else keeps
}

fn (mut st OwnershipState) mark_fn_return_owned(fn_name string) {
	if fn_name == '' || st.ownership_fns[fn_name] {
		return
	}
	st.own_summary_maps(ownership_summary_fns)
	st.ownership_fns[fn_name] = true
	if st.fns_logged {
		st.fns_added << fn_name
	}
}

// mark_fn_param_key_owned records the owned parameter `key` (`fn__param_N`). It
// returns false when the parameter was recorded already.
fn (mut st OwnershipState) mark_fn_param_key_owned(key string) bool {
	if st.ownership_fn_params[key] {
		return false
	}
	st.own_summary_maps(ownership_summary_fn_params)
	st.ownership_fn_params[key] = true
	if st.fn_params_logged {
		st.fn_params_added << key
	}
	return true
}

// ownership_clone_int_lists and the copies below are own_summary_maps' private
// copies of a summary map whose owner stays idle while the copy lives: they copy
// the lists, which the copy appends to, and share the owner's name keys.
fn ownership_clone_int_lists(src map[string][]int) map[string][]int {
	mut out := map[string][]int{}
	unsafe { map_clone_sharing_keys(&out, &src) }
	for _, mut values in out {
		values = values.clone()
	}
	return out
}

fn ownership_clone_return_param_slots(src map[string][]OwnershipReturnParamSlot) map[string][]OwnershipReturnParamSlot {
	mut out := map[string][]OwnershipReturnParamSlot{}
	unsafe { map_clone_sharing_keys(&out, &src) }
	for _, mut values in out {
		values = values.clone()
	}
	return out
}

fn ownership_clone_return_descs(src map[string][]OwnershipReturnDescendant) map[string][]OwnershipReturnDescendant {
	mut out := map[string][]OwnershipReturnDescendant{}
	unsafe { map_clone_sharing_keys(&out, &src) }
	for _, mut values in out {
		values = values.clone()
	}
	return out
}

fn ownership_clone_return_param_descs(src map[string][]OwnershipReturnParamDescendant) map[string][]OwnershipReturnParamDescendant {
	mut out := map[string][]OwnershipReturnParamDescendant{}
	unsafe { map_clone_sharing_keys(&out, &src) }
	for _, mut values in out {
		values = values.map(OwnershipReturnParamDescendant{ ...it, via: it.via.clone() })
	}
	return out
}

fn ownership_clone_param_descs(src map[string][]OwnershipParamDescendant) map[string][]OwnershipParamDescendant {
	mut out := map[string][]OwnershipParamDescendant{}
	unsafe { map_clone_sharing_keys(&out, &src) }
	for _, mut values in out {
		values = values.clone()
	}
	return out
}

fn ownership_clone_bool_lists(src map[string][]bool) map[string][]bool {
	mut out := unsafe { src.clone() }
	for _, mut values in out {
		values = values.clone()
	}
	return out
}

// ownership_clone_state_sharing gives a checker fork a private working state.
// The parent must leave its collected parameter flags frozen during a shared read.
fn ownership_clone_state_sharing(src &OwnershipState, share_params bool) &OwnershipState {
	mut st := ownership_fork_state_sharing_summaries(src, share_params)
	st.own_summaries()
	return st
}

// ownership_fork_state_sharing_summaries is ownership_clone_state_sharing without the
// copies of the program-wide summary maps, which stay shared until own_summaries.
fn ownership_fork_state_sharing_summaries(src &OwnershipState, share_params bool) &OwnershipState {
	return &OwnershipState{
		owned_vars:                       map[string]flat.NodeId{}
		owned_var_types:                  flat.TypeTextBindings{}
		moved_vars:                       map[string]MovedVar{}
		borrowed_vars:                    map[string][]BorrowInfo{}
		ownership_fns:                    src.ownership_fns
		fresh_array_returns:              src.fresh_array_returns
		fresh_string_returns:             src.fresh_string_returns
		option_string_returns:            src.option_string_returns
		ownership_fn_params:              src.ownership_fn_params
		ownership_fn_returns_param:       src.ownership_fn_returns_param
		ownership_fn_array_headers:       src.ownership_fn_array_headers
		ownership_fn_return_params:       src.ownership_fn_return_params
		ownership_fn_return_slots:        src.ownership_fn_return_slots
		ownership_fn_return_descs:        src.ownership_fn_return_descs
		ownership_fn_return_param_descs:  src.ownership_fn_return_param_descs
		ownership_fn_return_fn_values:    src.ownership_fn_return_fn_values
		ownership_fn_literal_ret_types:   map[string]Type{}
		ownership_fn_literal_param_types: map[string][]Type{}
		ownership_fn_param_mut:           if share_params {
			map[string][]bool{}
		} else {
			ownership_clone_bool_lists(src.ownership_fn_param_mut)
		}
		ownership_fn_param_mut_base:      if share_params {
			src
		} else {
			src.ownership_fn_param_mut_base
		}
		ownership_fn_param_descs:         src.ownership_fn_param_descs
		ownership_fn_param_desc_count:    src.ownership_fn_param_desc_count
		owned_structs:                    src.owned_structs
		copy_structs:                     src.copy_structs
		drop_structs:                     src.drop_structs
		drop_requirements:                map[string]map[u64]bool{}
		drop_at_fn_exit:                  map[string][]OwnershipDropEntry{}
		drop_at_returns:                  map[string][]OwnershipDropEntry{}
		drop_at_return_nodes:             map[string][]OwnershipDropEntry{}
		sum_return_local_sources:         src.sum_return_local_sources
		sum_value_transfer_sources:       src.sum_value_transfer_sources
		sum_move_reads:                   map[int]bool{}
		assoc_move_reads:                 map[int]OwnershipAssocRelease{}
		moved_assoc_base_owners:          map[string][]OwnershipAssocBaseMove{}
		sum_outer_store_local_sources:    src.sum_outer_store_local_sources
		sum_local_heap_sources:           src.sum_local_heap_sources
		sum_promoted_local_bindings:      src.sum_promoted_local_bindings
		drop_at_propagations:             map[string][]OwnershipDropEntry{}
		drop_at_loop_controls:            map[string][]OwnershipDropEntry{}
		drop_at_loop_iterations:          map[string][]OwnershipDropEntry{}
		drop_at_scope_exit:               map[string][]OwnershipDropEntry{}
		drop_return_counts:               map[string]int{}
		drop_propagation_counts:          map[string]int{}
		drop_loop_control_counts:         map[string]int{}
		drop_loop_iteration_counts:       map[string]int{}
		drop_scope_counts:                map[string]int{}
		or_body_scope_slots:              map[int]int{}
		drop_type_names:                  map[u32]bool{}
		field_drop_assigns:               map[int]u32{}
		value_receiver_methods:           src.value_receiver_methods
		owned_globals:                    src.owned_globals
		array_lengths:                    map[string]int{}
		ownership_fn_value_vars:          map[string]string{}
		frames:                           []OwnershipFrame{}
		branch_groups:                    []OwnershipBranchGroup{}
		pending_value_branch_groups:      []OwnershipBranchGroup{}
		pending_loop_label:               ''
		deferred_aggregate_consumption:   map[int]int{}
		index_move_reads:                 map[int]bool{}
		owned_sum_drop_reads:             map[int]bool{}
		receiver_alias_clone_reads:       map[int]bool{}
		borrowed_projection_actions:      map[int]OwnershipBorrowedProjectionAction{}
		autofree_checked_args:            map[int]OwnershipCheckedArg{}
		literal_sharing_args:             map[int]bool{}
		append_element_move_sources:      map[int]string{}
		multi_return_owned_slots:         map[u64]bool{}
		multi_return_clone_slots:         map[u64]bool{}
		pointer_index_aliases:            map[string]string{}
		borrowed_storage_clone_reads:     map[int]bool{}
		guard_move_reads:                 map[int]bool{}
		guard_call_slots:                 map[int]OwnershipGuardCallSlots{}
		map_fallbacks:                    map[int]int{}
		skip_drop_before_assign:          map[int]bool{}
		scope_frames:                     []OwnershipScopeFrame{}
		suppressed_checks:                0
		path_active:                      true
		shared_summaries:                 ownership_summary_maps
	}
}

// OwnershipSummaryListKey is a key that a state wrote in its copy of the summary
// list map `list_map` (see OwnershipState.list_keys_added).
struct OwnershipSummaryListKey {
	list_map u32
	key      string
}

// The program-wide summary maps that a fork shares with its parent until it
// writes them (OwnershipState.shared_summaries).
const ownership_summary_fns = u32(1) << 0
const ownership_summary_fn_params = u32(1) << 1
const ownership_summary_fn_returns_param = u32(1) << 2
const ownership_summary_fn_array_headers = u32(1) << 3
const ownership_summary_fn_return_params = u32(1) << 4
const ownership_summary_fn_return_slots = u32(1) << 5
const ownership_summary_fn_return_descs = u32(1) << 6
const ownership_summary_fn_return_param_descs = u32(1) << 7
const ownership_summary_fn_return_fn_values = u32(1) << 8
const ownership_summary_fn_param_descs = u32(1) << 9
const ownership_summary_owned_structs = u32(1) << 10
const ownership_summary_copy_structs = u32(1) << 11
const ownership_summary_drop_structs = u32(1) << 12
const ownership_summary_sum_return_local_sources = u32(1) << 13
const ownership_summary_sum_value_transfer_sources = u32(1) << 14
const ownership_summary_sum_outer_store_local_sources = u32(1) << 15
const ownership_summary_sum_local_heap_sources = u32(1) << 16
const ownership_summary_sum_promoted_local_bindings = u32(1) << 17
const ownership_summary_value_receiver_methods = u32(1) << 18
const ownership_summary_owned_globals = u32(1) << 19
const ownership_summary_fresh_array_returns = u32(1) << 20
const ownership_summary_maps = (u32(1) << 21) - 1
// The per-function list maps, whose merges walk only the keys a copy wrote.
const ownership_summary_list_maps = ownership_summary_fn_returns_param | ownership_summary_fn_array_headers | ownership_summary_fn_return_params | ownership_summary_fn_return_slots | ownership_summary_fn_return_descs | ownership_summary_fn_return_param_descs | ownership_summary_fn_return_fn_values | ownership_summary_fn_param_descs

// log_summary_list_key records that `key` of the summary list map `list_map` was
// written, when this state logs the writes of its copy of that map.
@[inline]
fn (mut st OwnershipState) log_summary_list_key(list_map u32, key string) {
	if st.list_keys_logged & list_map != 0 {
		st.list_keys_added << OwnershipSummaryListKey{
			list_map: list_map
			key:      key
		}
	}
}

// summary_list_keys returns the keys logged for the summary list map `list_map`.
fn (st &OwnershipState) summary_list_keys(list_map u32) []string {
	mut keys := []string{}
	for logged in st.list_keys_added {
		if logged.list_map == list_map {
			keys << logged.key
		}
	}
	return keys
}

// own_summaries gives a fork its private copies of the program-wide summary maps
// before it writes one of them.
fn (mut st OwnershipState) own_summaries() {
	st.own_summary_maps(ownership_summary_maps)
}

// own_summary_maps is own_summaries for the maps in `maps` (ownership_summary_*):
// most forks write only one or two of them.
fn (mut st OwnershipState) own_summary_maps(maps u32) {
	shared := st.shared_summaries & maps
	if shared == 0 {
		return
	}
	st.shared_summaries &= ~maps
	// The copies below start equal to the parent's maps: log what is written next.
	st.list_keys_logged |= shared & ownership_summary_list_maps
	if shared & ownership_summary_fns != 0 {
		unsafe { map_clone_sharing_keys(&st.ownership_fns, &st.ownership_fns) }
		st.fns_logged = true
	}
	if shared & ownership_summary_fresh_array_returns != 0 {
		st.fresh_array_returns = st.fresh_array_returns.clone()
		st.fresh_string_returns = st.fresh_string_returns.clone()
		st.option_string_returns = st.option_string_returns.clone()
	}
	if shared & ownership_summary_fn_params != 0 {
		unsafe { map_clone_sharing_keys(&st.ownership_fn_params, &st.ownership_fn_params) }
		st.fn_params_logged = true
	}
	if shared & ownership_summary_fn_returns_param != 0 {
		st.ownership_fn_returns_param = ownership_clone_int_lists(st.ownership_fn_returns_param)
	}
	if shared & ownership_summary_fn_array_headers != 0 {
		st.ownership_fn_array_headers = ownership_clone_int_lists(st.ownership_fn_array_headers)
	}
	if shared & ownership_summary_fn_return_params != 0 {
		st.ownership_fn_return_params = ownership_clone_return_param_slots(st.ownership_fn_return_params)
	}
	if shared & ownership_summary_fn_return_slots != 0 {
		st.ownership_fn_return_slots = ownership_clone_int_lists(st.ownership_fn_return_slots)
	}
	if shared & ownership_summary_fn_return_descs != 0 {
		st.ownership_fn_return_descs = ownership_clone_return_descs(st.ownership_fn_return_descs)
	}
	if shared & ownership_summary_fn_return_param_descs != 0 {
		st.ownership_fn_return_param_descs = ownership_clone_return_param_descs(st.ownership_fn_return_param_descs)
	}
	if shared & ownership_summary_fn_return_fn_values != 0 {
		unsafe { map_clone_sharing_keys(&st.ownership_fn_return_fn_values, &st.ownership_fn_return_fn_values) }
	}
	if shared & ownership_summary_fn_param_descs != 0 {
		st.ownership_fn_param_descs = ownership_clone_param_descs(st.ownership_fn_param_descs)
	}
	if shared & ownership_summary_owned_structs != 0 {
		st.owned_structs = st.owned_structs.clone()
	}
	if shared & ownership_summary_copy_structs != 0 {
		st.copy_structs = st.copy_structs.clone()
	}
	if shared & ownership_summary_drop_structs != 0 {
		st.drop_structs = st.drop_structs.clone()
	}
	if shared & ownership_summary_sum_return_local_sources != 0 {
		st.sum_return_local_sources = ownership_clone_drop_lists(st.sum_return_local_sources)
	}
	if shared & ownership_summary_sum_value_transfer_sources != 0 {
		st.sum_value_transfer_sources = st.sum_value_transfer_sources.clone()
	}
	if shared & ownership_summary_sum_outer_store_local_sources != 0 {
		st.sum_outer_store_local_sources = ownership_clone_drop_lists(st.sum_outer_store_local_sources)
	}
	if shared & ownership_summary_sum_local_heap_sources != 0 {
		st.sum_local_heap_sources = ownership_clone_drop_lists(st.sum_local_heap_sources)
	}
	if shared & ownership_summary_sum_promoted_local_bindings != 0 {
		st.sum_promoted_local_bindings = st.sum_promoted_local_bindings.clone()
	}
	if shared & ownership_summary_value_receiver_methods != 0 {
		unsafe { map_clone_sharing_keys(&st.value_receiver_methods, &st.value_receiver_methods) }
	}
	if shared & ownership_summary_owned_globals != 0 {
		st.owned_globals = st.owned_globals.clone()
	}
}

// own_drop_records gives an observation fork its private copies of the drop
// records before it writes one of them.
fn (mut st OwnershipState) own_drop_records() {
	if !st.drop_records_shared {
		return
	}
	st.drop_records_shared = false
	st.drop_at_fn_exit = ownership_clone_drop_lists(st.drop_at_fn_exit)
	st.drop_at_returns = ownership_clone_drop_lists(st.drop_at_returns)
	st.drop_at_return_nodes = ownership_clone_drop_lists(st.drop_at_return_nodes)
	st.drop_at_propagations = ownership_clone_drop_lists(st.drop_at_propagations)
	st.drop_at_loop_controls = ownership_clone_drop_lists(st.drop_at_loop_controls)
	st.drop_at_loop_iterations = ownership_clone_drop_lists(st.drop_at_loop_iterations)
	st.drop_at_scope_exit = ownership_clone_drop_lists(st.drop_at_scope_exit)
	st.drop_return_counts = st.drop_return_counts.clone()
	st.drop_propagation_counts = st.drop_propagation_counts.clone()
	st.drop_loop_control_counts = st.drop_loop_control_counts.clone()
	st.drop_loop_iteration_counts = st.drop_loop_iteration_counts.clone()
	st.drop_scope_counts = st.drop_scope_counts.clone()
	st.or_body_scope_slots = st.or_body_scope_slots.clone()
}

fn (mut tc TypeChecker) ownership_fork_for_parallel_check(src &TypeChecker, share_summaries bool) {
	if src.ownership == unsafe { nil } {
		tc.ownership = unsafe { nil }
		return
	}
	// Scoped checking always uses forks, including for the main thread. In an
	// unscoped parallel check, the main thread can register literals directly.
	if share_summaries {
		// The caller keeps `src` idle while this fork is alive (own_summaries).
		tc.ownership = ownership_fork_state_sharing_summaries(src.ownership, src.scope_parallel_check_workers)
		return
	}
	tc.ownership = ownership_clone_state_sharing(src.ownership, src.scope_parallel_check_workers)
}

fn ownership_clone_borrows(src map[string][]BorrowInfo) map[string][]BorrowInfo {
	mut out := unsafe { src.clone() }
	for _, mut values in out {
		values = values.clone()
	}
	return out
}

fn ownership_clone_drop_lists(src map[string][]OwnershipDropEntry) map[string][]OwnershipDropEntry {
	mut out := unsafe { src.clone() }
	for _, mut values in out {
		values = values.clone()
	}
	return out
}

fn ownership_clone_frame(frame OwnershipFrame) OwnershipFrame {
	return OwnershipFrame{
		...frame
		owned_vars:      frame.owned_vars.clone()
		owned_var_types: frame.owned_var_types.clone()
		moved_vars:      frame.moved_vars.clone()
		borrowed_vars:   ownership_clone_borrows(frame.borrowed_vars)
		array_lengths:   frame.array_lengths.clone()
		fn_value_vars:   frame.fn_value_vars.clone()
		pointer_aliases: frame.pointer_aliases.clone()
		scope_frames:    ownership_clone_scope_frames(frame.scope_frames)
	}
}

fn ownership_clone_frames(frames []OwnershipFrame) []OwnershipFrame {
	mut result := []OwnershipFrame{cap: frames.len}
	for frame in frames { result << ownership_clone_frame(frame) }
	return result
}

fn ownership_clone_branch_groups(groups []OwnershipBranchGroup) []OwnershipBranchGroup {
	mut result := []OwnershipBranchGroup{cap: groups.len}
	for group in groups {
		result << OwnershipBranchGroup{
			...group
			base:      ownership_clone_frame(group.base)
			branches:  ownership_clone_frames(group.branches)
			continues: ownership_clone_frames(group.continues)
		}
	}
	return result
}

// Ownership observation can resolve a chained call. Retain its active analysis state
// in private storage. Cleanup output is consumed by lowering, outside the observation.
fn ownership_clone_state_for_observation(src &OwnershipState) &OwnershipState {
	// The parent is suspended while the observation runs, so its program-wide summaries
	// are shared and copied only if the observation records a new fact.
	mut result := ownership_fork_state_sharing_summaries(src, true)
	result.owned_vars = src.owned_vars.clone()
	result.owned_var_types = src.owned_var_types.clone()
	result.moved_vars = src.moved_vars.clone()
	result.leaked_strings = src.leaked_strings.clone()
	result.borrowed_vars = ownership_clone_borrows(src.borrowed_vars)
	result.ownership_fn_literal_ret_types = src.ownership_fn_literal_ret_types.clone()
	for key, values in src.ownership_fn_literal_param_types {
		result.ownership_fn_literal_param_types[key] = values.clone()
	}
	// The drop records accumulate over a whole check batch; most observations only
	// read them. Share them until the observation records a drop (own_drop_records).
	result.drop_at_fn_exit = src.drop_at_fn_exit
	result.drop_at_returns = src.drop_at_returns
	result.drop_at_return_nodes = src.drop_at_return_nodes
	result.drop_at_propagations = src.drop_at_propagations
	result.drop_at_loop_controls = src.drop_at_loop_controls
	result.drop_at_loop_iterations = src.drop_at_loop_iterations
	result.drop_at_scope_exit = src.drop_at_scope_exit
	result.drop_return_counts = src.drop_return_counts
	result.drop_propagation_counts = src.drop_propagation_counts
	result.drop_loop_control_counts = src.drop_loop_control_counts
	result.drop_loop_iteration_counts = src.drop_loop_iteration_counts
	result.drop_scope_counts = src.drop_scope_counts
	result.or_body_scope_slots = src.or_body_scope_slots
	result.drop_records_shared = true
	result.drop_type_names = src.drop_type_names.clone()
	result.field_drop_assigns = src.field_drop_assigns.clone()
	result.array_lengths = src.array_lengths.clone()
	result.ownership_fn_value_vars = src.ownership_fn_value_vars.clone()
	result.cur_fn = src.cur_fn
	result.frames = ownership_clone_frames(src.frames)
	result.branch_groups = ownership_clone_branch_groups(src.branch_groups)
	result.pending_value_branch_groups = ownership_clone_branch_groups(src.pending_value_branch_groups)
	result.pending_loop_label = src.pending_loop_label
	result.deferred_aggregate_consumption = src.deferred_aggregate_consumption.clone()
	result.index_move_reads = src.index_move_reads.clone()
	result.owned_sum_drop_reads = src.owned_sum_drop_reads.clone()
	result.sum_move_reads = src.sum_move_reads.clone()
	result.assoc_guards = src.assoc_guards.clone()
	result.assoc_move_reads = src.assoc_move_reads.clone()
	result.moved_assoc_base_owners = ownership_clone_assoc_base_moves(src.moved_assoc_base_owners)
	result.receiver_alias_clone_reads = src.receiver_alias_clone_reads.clone()
	result.borrowed_projection_actions = src.borrowed_projection_actions.clone()
	result.autofree_checked_args = src.autofree_checked_args.clone()
	result.literal_sharing_args = src.literal_sharing_args.clone()
	result.append_element_move_sources = src.append_element_move_sources.clone()
	result.multi_return_owned_slots = src.multi_return_owned_slots.clone()
	result.multi_return_clone_slots = src.multi_return_clone_slots.clone()
	result.pointer_index_aliases = src.pointer_index_aliases.clone()
	result.borrowed_storage_clone_reads = src.borrowed_storage_clone_reads.clone()
	result.guard_move_reads = src.guard_move_reads.clone()
	result.guard_call_slots = src.guard_call_slots.clone()
	result.map_fallbacks = src.map_fallbacks.clone()
	result.skip_drop_before_assign = src.skip_drop_before_assign.clone()
	result.scope_frames = ownership_clone_scope_frames(src.scope_frames)
	result.suppressed_checks = src.suppressed_checks
	result.path_active = src.path_active
	result.library_body_depth = src.library_body_depth
	return result
}

// Ownership results outlive a checker batch: promote nested payloads while
// leaving branch/frame snapshots in the disposable worker arena. Map insertion
// already owns its keys.

fn ownership_merge_source_type_set(mut dst map[u32]bool, src map[u32]bool) {
	for key, value in src {
		if value && !dst[key] { dst[key] = true }
	}
}

fn ownership_merge_bool_map(mut dst map[string]bool, src map[string]bool) {
	for key, value in src {
		if value && !dst[key] {
			dst[key] = true
		}
	}
}

fn ownership_merge_bool_keys(mut dst map[string]bool, keys []string) {
	for key in keys {
		if !dst[key] {
			dst[key] = true
		}
	}
}

fn ownership_merge_string_map(mut dst map[string]string, src map[string]string) {
	for key, value in src {
		if key !in dst {
			dst[key] = value.clone()
		}
	}
}

fn ownership_merge_int_lists(mut dst map[string][]int, src map[string][]int) {
	for key, values in src {
		ownership_merge_int_list(mut dst, key, values)
	}
}

// ownership_merge_int_lists_keys is ownership_merge_int_lists for the `keys` of `src`.
fn ownership_merge_int_lists_keys(mut dst map[string][]int, src map[string][]int, keys []string) {
	for key in keys {
		ownership_merge_int_list(mut dst, key, src[key] or { continue })
	}
}

fn ownership_merge_int_list(mut dst map[string][]int, key string, values []int) {
	mut present := true
	mut merged := dst[key] or {
		present = false
		[]int{}
	}
	before := merged.len
	for value in values {
		if value !in merged {
			merged << value
		}
	}
	// A list that gains nothing is left as it is.
	if !present || merged.len != before {
		dst[key] = merged
	}
}

fn ownership_return_param_slot_in(values []OwnershipReturnParamSlot, needle OwnershipReturnParamSlot) bool {
	for value in values {
		if value.param_idx == needle.param_idx && value.slot_idx == needle.slot_idx {
			return true
		}
	}
	return false
}

fn ownership_merge_return_param_slots(mut dst map[string][]OwnershipReturnParamSlot, src map[string][]OwnershipReturnParamSlot) {
	for key, values in src {
		ownership_merge_return_param_slot_list(mut dst, key, values)
	}
}

fn ownership_merge_return_param_slots_keys(mut dst map[string][]OwnershipReturnParamSlot, src map[string][]OwnershipReturnParamSlot, keys []string) {
	for key in keys {
		ownership_merge_return_param_slot_list(mut dst, key, src[key] or { continue })
	}
}

fn ownership_merge_return_param_slot_list(mut dst map[string][]OwnershipReturnParamSlot, key string, values []OwnershipReturnParamSlot) {
	mut merged := dst[key] or { []OwnershipReturnParamSlot{} }
	for value in values {
		if !ownership_return_param_slot_in(merged, value) {
			merged << value
		}
	}
	dst[key] = merged
}

fn ownership_return_desc_in(values []OwnershipReturnDescendant, needle OwnershipReturnDescendant) bool {
	for value in values {
		if value.slot_idx == needle.slot_idx && value.suffix == needle.suffix {
			return true
		}
	}
	return false
}

fn ownership_merge_return_descs(mut dst map[string][]OwnershipReturnDescendant, src map[string][]OwnershipReturnDescendant) {
	for key, values in src {
		ownership_merge_return_desc_list(mut dst, key, values)
	}
}

fn ownership_merge_return_descs_keys(mut dst map[string][]OwnershipReturnDescendant, src map[string][]OwnershipReturnDescendant, keys []string) {
	for key in keys {
		ownership_merge_return_desc_list(mut dst, key, src[key] or { continue })
	}
}

fn ownership_merge_return_desc_list(mut dst map[string][]OwnershipReturnDescendant, key string, values []OwnershipReturnDescendant) {
	mut merged := dst[key] or { []OwnershipReturnDescendant{} }
	for value in values {
		if !ownership_return_desc_in(merged, value) {
			merged << OwnershipReturnDescendant{
				...value
				suffix:    value.suffix.clone()
				type_name: value.type_name
			}
		}
	}
	dst[key] = merged
}

fn ownership_return_param_desc_in(values []OwnershipReturnParamDescendant, needle OwnershipReturnParamDescendant) bool {
	for value in values {
		if ownership_return_param_desc_subsumes(value, needle) {
			return true
		}
	}
	return false
}

// A shallower alias path is a conservative representation of any alias below
// it. This also makes the return-alias fixed point converge for recursive call
// graphs instead of growing paths such as `.next.next...` without bound.
fn ownership_return_param_desc_subsumes(existing OwnershipReturnParamDescendant, candidate OwnershipReturnParamDescendant) bool {
	return existing.param_idx == candidate.param_idx && existing.slot_idx == candidate.slot_idx
		&& (existing.source_is_prefix || !candidate.source_is_prefix)
		&& ownership_storage_suffix_contains(existing.source_suffix, candidate.source_suffix)
		&& ownership_storage_suffix_contains(existing.target_suffix, candidate.target_suffix)
}

fn ownership_storage_suffix_contains(parent string, child string) bool {
	return parent == child
		|| (parent == '' && child != '' && child[0] in [`.`, `[`])
		|| ownership_storage_key_is_descendant(child, parent)
}

fn ownership_merge_return_param_descs(mut dst map[string][]OwnershipReturnParamDescendant, src map[string][]OwnershipReturnParamDescendant) {
	for key, values in src {
		ownership_merge_return_param_desc_list(mut dst, key, values)
	}
}

fn ownership_merge_return_param_descs_keys(mut dst map[string][]OwnershipReturnParamDescendant, src map[string][]OwnershipReturnParamDescendant, keys []string) {
	for key in keys {
		ownership_merge_return_param_desc_list(mut dst, key, src[key] or { continue })
	}
}

fn ownership_merge_return_param_desc_list(mut dst map[string][]OwnershipReturnParamDescendant, key string, values []OwnershipReturnParamDescendant) {
	mut merged := dst[key] or { []OwnershipReturnParamDescendant{} }
	for value in values {
		if !ownership_return_param_desc_in(merged, value) {
			merged << OwnershipReturnParamDescendant{
				...value
				source_suffix: value.source_suffix.clone()
				target_suffix: value.target_suffix.clone()
				via:           value.via.map(it.clone())
			}
		}
	}
	dst[key] = merged
}

fn ownership_param_desc_in(values []OwnershipParamDescendant, needle OwnershipParamDescendant) bool {
	for value in values {
		if value.param_idx == needle.param_idx && value.suffix == needle.suffix {
			return true
		}
	}
	return false
}

fn ownership_merge_param_descs(mut dst map[string][]OwnershipParamDescendant, src map[string][]OwnershipParamDescendant) int {
	mut added := 0
	for key, values in src {
		added += ownership_merge_param_desc_list(mut dst, key, values)
	}
	return added
}

fn ownership_merge_param_descs_keys(mut dst map[string][]OwnershipParamDescendant, src map[string][]OwnershipParamDescendant, keys []string) int {
	mut added := 0
	for key in keys {
		added += ownership_merge_param_desc_list(mut dst, key, src[key] or { continue })
	}
	return added
}

fn ownership_merge_param_desc_list(mut dst map[string][]OwnershipParamDescendant, key string, values []OwnershipParamDescendant) int {
	mut added := 0
	mut merged := dst[key] or { []OwnershipParamDescendant{} }
	for value in values {
		if !ownership_param_desc_in(merged, value) {
			merged << OwnershipParamDescendant{
				...value
				suffix:    value.suffix.clone()
				type_name: value.type_name
			}
			added++
		}
	}
	dst[key] = merged
	return added
}

fn ownership_merge_type_map(mut dst map[string]Type, src map[string]Type) {
	for key, value in src {
		if key !in dst {
			dst[key] = clone_owned_type(value)
		}
	}
}

fn ownership_merge_type_lists(mut dst map[string][]Type, src map[string][]Type) {
	for key, values in src {
		if key !in dst {
			dst[key] = clone_owned_types(values)
		}
	}
}

fn ownership_merge_fn_value_returns(mut dst map[string]string, src map[string]string) {
	for key, value in src {
		ownership_merge_fn_value_return(mut dst, key, value)
	}
}

fn ownership_merge_fn_value_returns_keys(mut dst map[string]string, src map[string]string, keys []string) {
	for key in keys {
		ownership_merge_fn_value_return(mut dst, key, src[key] or { continue })
	}
}

fn ownership_merge_fn_value_return(mut dst map[string]string, key string, value string) {
	if existing := dst[key] {
		if existing.len > 0 && value.len > 0 && existing != value {
			dst[key] = ''
		}
	} else {
		dst[key] = value.clone()
	}
}

// ownership_clone_strings copies worker-owned strings into the merging checker.
fn ownership_clone_strings(src []string) []string {
	if src.len == 0 {
		return []string{}
	}
	mut out := []string{cap: src.len}
	for value in src {
		out << value.clone()
	}
	return out
}

fn ownership_merge_drop_lists_by_name(mut dst map[string][]OwnershipDropEntry, src map[string][]OwnershipDropEntry) {
	for key, entries in src {
		dst[key] = entries.map(OwnershipDropEntry{
			...it
			name:          it.name.clone()
			type_name:     it.type_name
			moved_paths:   ownership_clone_strings(it.moved_paths)
			escaped_paths: ownership_clone_strings(it.escaped_paths)
		})
	}
}

fn ownership_merge_drop_entries(existing []OwnershipDropEntry, extra []OwnershipDropEntry) []OwnershipDropEntry {
	mut merged := existing.clone()
	mut names := map[string]bool{}
	for entry in merged {
		names[entry.name] = true
	}
	for entry in extra {
		if entry.name !in names {
			merged << entry
			names[entry.name] = true
		}
	}
	return merged
}

// ownership_merge_generated_index_moves keeps the index reads that a generic
// body check recorded as moved out of their container. The fork's decisions are
// otherwise discarded with it, and transform lowers clones of the template from
// these source nodes (see note_generated_ownership_copy).
fn (mut tc TypeChecker) ownership_merge_generated_index_moves(w &TypeChecker) {
	if tc.ownership == unsafe { nil } || w.ownership == unsafe { nil } {
		return
	}
	mut dst := tc.ownership
	src := w.ownership
	for id, moved in src.index_move_reads {
		if moved {
			dst.index_move_reads[id] = true
		}
	}
}

fn (mut tc TypeChecker) ownership_merge_parallel_check_worker(w &TypeChecker) {
	own_time_sw := time.new_stopwatch()
	defer {
		tc.ownership_time_ns += own_time_sw.elapsed().nanoseconds()
	}
	if tc.ownership == unsafe { nil } || w.ownership == unsafe { nil } {
		return
	}
	mut dst := tc.ownership
	dst.own_summaries()
	dst.own_drop_records()
	src := w.ownership
	// A summary map that a fork never wrote is still this checker's own map:
	// merging it into itself changes nothing.
	own := ~src.shared_summaries
	// A worker can merge batches before it is merged into its own parent.
	// The writes below bypass its logs, so publish affected maps in full.
	if own & ownership_summary_fns != 0 {
		dst.fns_logged = false
	}
	if own & ownership_summary_fn_params != 0 {
		dst.fn_params_logged = false
	}
	dst.list_keys_logged &= ~own
	// A copy that logged its keys differs from this checker's map in those keys
	// alone: the keys of the map it copied are set here as well.
	if own & ownership_summary_fns != 0 {
		if src.fns_logged {
			ownership_merge_bool_keys(mut dst.ownership_fns, src.fns_added)
		} else {
			ownership_merge_bool_map(mut dst.ownership_fns, src.ownership_fns)
		}
	}
	if own & ownership_summary_fresh_array_returns != 0 {
		ownership_merge_bool_map(mut dst.fresh_array_returns, src.fresh_array_returns)
		ownership_merge_bool_map(mut dst.fresh_string_returns, src.fresh_string_returns)
		ownership_merge_bool_map(mut dst.option_string_returns, src.option_string_returns)
	}
	if own & ownership_summary_fn_params != 0 {
		if src.fn_params_logged {
			ownership_merge_bool_keys(mut dst.ownership_fn_params, src.fn_params_added)
		} else {
			ownership_merge_bool_map(mut dst.ownership_fn_params, src.ownership_fn_params)
		}
	}
	// A logged copy of a list map differs from the map it copied in the keys it
	// logged alone, and lists only grow: merge those keys, in the order written.
	logged := src.list_keys_logged
	if own & ownership_summary_fn_returns_param != 0 {
		if logged & ownership_summary_fn_returns_param != 0 {
			ownership_merge_int_lists_keys(mut dst.ownership_fn_returns_param, src.ownership_fn_returns_param,
				src.summary_list_keys(ownership_summary_fn_returns_param))
		} else {
			ownership_merge_int_lists(mut dst.ownership_fn_returns_param, src.ownership_fn_returns_param)
		}
	}
	if own & ownership_summary_fn_array_headers != 0 {
		if logged & ownership_summary_fn_array_headers != 0 {
			ownership_merge_int_lists_keys(mut dst.ownership_fn_array_headers, src.ownership_fn_array_headers,
				src.summary_list_keys(ownership_summary_fn_array_headers))
		} else {
			ownership_merge_int_lists(mut dst.ownership_fn_array_headers, src.ownership_fn_array_headers)
		}
	}
	if own & ownership_summary_fn_return_params != 0 {
		if logged & ownership_summary_fn_return_params != 0 {
			ownership_merge_return_param_slots_keys(mut dst.ownership_fn_return_params, src.ownership_fn_return_params,
				src.summary_list_keys(ownership_summary_fn_return_params))
		} else {
			ownership_merge_return_param_slots(mut dst.ownership_fn_return_params, src.ownership_fn_return_params)
		}
	}
	if own & ownership_summary_fn_return_slots != 0 {
		if logged & ownership_summary_fn_return_slots != 0 {
			ownership_merge_int_lists_keys(mut dst.ownership_fn_return_slots, src.ownership_fn_return_slots,
				src.summary_list_keys(ownership_summary_fn_return_slots))
		} else {
			ownership_merge_int_lists(mut dst.ownership_fn_return_slots, src.ownership_fn_return_slots)
		}
	}
	if own & ownership_summary_fn_return_descs != 0 {
		if logged & ownership_summary_fn_return_descs != 0 {
			ownership_merge_return_descs_keys(mut dst.ownership_fn_return_descs, src.ownership_fn_return_descs,
				src.summary_list_keys(ownership_summary_fn_return_descs))
		} else {
			ownership_merge_return_descs(mut dst.ownership_fn_return_descs, src.ownership_fn_return_descs)
		}
	}
	if own & ownership_summary_fn_return_param_descs != 0 {
		if logged & ownership_summary_fn_return_param_descs != 0 {
			ownership_merge_return_param_descs_keys(mut dst.ownership_fn_return_param_descs,
				src.ownership_fn_return_param_descs, src.summary_list_keys(ownership_summary_fn_return_param_descs))
		} else {
			ownership_merge_return_param_descs(mut dst.ownership_fn_return_param_descs, src.ownership_fn_return_param_descs)
		}
	}
	if own & ownership_summary_fn_return_fn_values != 0 {
		if logged & ownership_summary_fn_return_fn_values != 0 {
			ownership_merge_fn_value_returns_keys(mut dst.ownership_fn_return_fn_values, src.ownership_fn_return_fn_values,
				src.summary_list_keys(ownership_summary_fn_return_fn_values))
		} else {
			ownership_merge_fn_value_returns(mut dst.ownership_fn_return_fn_values, src.ownership_fn_return_fn_values)
		}
	}
	if own & ownership_summary_fn_param_descs != 0 {
		if logged & ownership_summary_fn_param_descs != 0 {
			dst.ownership_fn_param_desc_count += ownership_merge_param_descs_keys(mut dst.ownership_fn_param_descs,
				src.ownership_fn_param_descs, src.summary_list_keys(ownership_summary_fn_param_descs))
		} else {
			dst.ownership_fn_param_desc_count += ownership_merge_param_descs(mut dst.ownership_fn_param_descs, src.ownership_fn_param_descs)
		}
	}
	if own & ownership_summary_owned_structs != 0 {
		ownership_merge_source_type_set(mut dst.owned_structs, src.owned_structs)
	}
	if own & ownership_summary_copy_structs != 0 {
		ownership_merge_source_type_set(mut dst.copy_structs, src.copy_structs)
	}
	if own & ownership_summary_drop_structs != 0 {
		ownership_merge_source_type_set(mut dst.drop_structs, src.drop_structs)
	}
	if own & ownership_summary_sum_return_local_sources != 0 {
		ownership_merge_drop_lists_by_name(mut dst.sum_return_local_sources, src.sum_return_local_sources)
	}
	if own & ownership_summary_sum_outer_store_local_sources != 0 {
		ownership_merge_drop_lists_by_name(mut dst.sum_outer_store_local_sources, src.sum_outer_store_local_sources)
	}
	if own & ownership_summary_sum_local_heap_sources != 0 {
		ownership_merge_drop_lists_by_name(mut dst.sum_local_heap_sources, src.sum_local_heap_sources)
	}
	if own & ownership_summary_sum_promoted_local_bindings != 0 {
		ownership_merge_bool_map(mut dst.sum_promoted_local_bindings, src.sum_promoted_local_bindings)
	}
	if own & ownership_summary_sum_value_transfer_sources != 0 {
		for expr, source in src.sum_value_transfer_sources {
			// map values are copied by header, not by bytes; the source may live in
			// the disposable round arena that is released right after this merge.
			dst.sum_value_transfer_sources[expr] = source.clone()
		}
	}
	if own & ownership_summary_value_receiver_methods != 0 {
		ownership_merge_bool_map(mut dst.value_receiver_methods, src.value_receiver_methods)
	}
	if own & ownership_summary_owned_globals != 0 {
		ownership_merge_type_text_bindings(mut dst.owned_globals, src.owned_globals)
	}
	ownership_merge_type_map(mut dst.ownership_fn_literal_ret_types, src.ownership_fn_literal_ret_types)
	ownership_merge_type_lists(mut dst.ownership_fn_literal_param_types, src.ownership_fn_literal_param_types)
	for key, values in src.ownership_fn_param_mut {
		if dst.fn_param_mut(key) == none {
			dst.ownership_fn_param_mut[key] = values.clone()
		}
	}
	ownership_merge_drop_lists_by_name(mut dst.drop_at_fn_exit, src.drop_at_fn_exit)
	ownership_merge_drop_lists_by_name(mut dst.drop_at_returns, src.drop_at_returns)
	ownership_merge_drop_lists_by_name(mut dst.drop_at_return_nodes, src.drop_at_return_nodes)
	for expr, moved in src.sum_move_reads {
		if moved { dst.sum_move_reads[expr] = true }
	}
	for expr, guard in src.assoc_guards { dst.assoc_guards[expr] = guard }
	for expr, moved in src.assoc_move_reads {
		if moved == .immediate { dst.assoc_move_reads[expr] = .immediate }
	}
	ownership_merge_drop_lists_by_name(mut dst.drop_at_propagations, src.drop_at_propagations)
	ownership_merge_drop_lists_by_name(mut dst.drop_at_loop_controls, src.drop_at_loop_controls)
	ownership_merge_drop_lists_by_name(mut dst.drop_at_loop_iterations, src.drop_at_loop_iterations)
	ownership_merge_drop_lists_by_name(mut dst.drop_at_scope_exit, src.drop_at_scope_exit)
	for id, slots in src.or_body_scope_slots {
		dst.or_body_scope_slots[id] = slots
	}
	ownership_merge_source_type_set(mut dst.drop_type_names, src.drop_type_names)
	for id, typ in src.field_drop_assigns {
		dst.field_drop_assigns[id] = typ
	}
	for id, consumed in src.owned_sum_drop_reads {
		if consumed {
			dst.owned_sum_drop_reads[id] = true
		}
	}
	for id, moved in src.index_move_reads {
		if moved {
			dst.index_move_reads[id] = true
		}
	}
	for id, cloned in src.receiver_alias_clone_reads {
		if cloned {
			dst.receiver_alias_clone_reads[id] = true
		}
	}
	for id, action in src.borrowed_projection_actions {
		dst.borrowed_projection_actions[id] = action
	}
	for id, arg in src.autofree_checked_args {
		dst.autofree_checked_args[id] = arg
	}
	for id, _ in src.literal_sharing_args {
		dst.literal_sharing_args[id] = true
	}
	for id, source in src.append_element_move_sources {
		dst.append_element_move_sources[id] = source
	}
	for slot, owned in src.multi_return_owned_slots {
		dst.multi_return_owned_slots[slot] = owned
	}
	for slot, cloned in src.multi_return_clone_slots {
		dst.multi_return_clone_slots[slot] = cloned
	}
	for id, cloned in src.borrowed_storage_clone_reads {
		if cloned {
			dst.borrowed_storage_clone_reads[id] = true
		}
	}
	for id, moved in src.guard_move_reads {
		if moved {
			dst.guard_move_reads[id] = true
		}
	}
	for id, slots in src.guard_call_slots {
		dst.guard_call_slots[id] = slots
	}
	for id, index in src.map_fallbacks {
		dst.map_fallbacks[id] = index
	}
	for id, skip in src.skip_drop_before_assign {
		if skip {
			dst.skip_drop_before_assign[id] = true
		}
	}
	for id, keeps in src.library_file_ids {
		if keeps {
			dst.library_file_ids[id] = true
		}
	}
}

fn (mut tc TypeChecker) ownership_state() &OwnershipState {
	if tc.ownership == unsafe { nil } {
		tc.ownership = new_ownership_state()
	}
	return tc.ownership
}

fn (tc &TypeChecker) ownership_checks_suppressed() bool {
	return tc.ownership != unsafe { nil }
		&& (tc.ownership.suppressed_checks > 0 || tc.ownership.library_body_depth > 0)
}

// ownership_file_keeps_value_semantics reports whether the functions declared in `file` keep
// V's value semantics in ownership mode. These are the standard library modules that a
// program imports, except `builtin`, which is written for ownership, and imported modules
// whose v.mod declares `value_semantics: true`. Such a library shares strings, arrays and
// structs as garbage-collected values: its by-value parameters, locals and loop variables do
// not become owners, so it never moves or drops them, and the program's call sites decide
// what crosses into it. Autofree builds the compiler itself from the library, so it keeps
// checking every body.
fn (mut tc TypeChecker) ownership_file_keeps_value_semantics(file string) bool {
	if tc.autofree_mode || file == '' || tc.compiler_vroot == '' {
		return false
	}
	// Tool helper builds (`v test` builds vtest, a failed C compilation builds
	// the bug-report sender) are compiler infrastructure, not the program being
	// compiled. Like vlib modules, their sources keep V's value semantics so a
	// target's ownership mode cannot break the tools that launch the target.
	tools_dir := tc.compiler_vroot.replace('\\', '/').trim_right('/') + '/cmd/tools'
	if tc.a.real_source_path(file).replace('\\', '/').starts_with(tools_dir + '/') {
		return true
	}
	// A value-semantics module may be imported from a project directory or a -path root,
	// which make its files diagnostic files as well.
	if tc.ownership_file_in_value_semantics_module(file) {
		return true
	}
	if tc.diagnostic_files.len == 0 || file in tc.diagnostic_files {
		return false
	}
	mut st := tc.ownership_state()
	if cached := st.library_files[file] {
		return cached
	}
	vlib := tc.memo_real_path(tc.compiler_vroot.trim_right('/\\') + '/vlib').replace('\\',
		'/').trim_right('/')
	path := tc.a.real_source_path(file).replace('\\', '/')
	keeps := vlib.len > 0 && path.starts_with(vlib + '/') && !path.starts_with(vlib + '/builtin/')
	st.library_files[file] = keeps
	return keeps
}

// ownership_file_in_value_semantics_module reports whether `file` belongs to a module whose
// nearest v.mod declares `value_semantics: true`. The project being compiled is checked in
// full even when its own v.mod declares it.
fn (mut tc TypeChecker) ownership_file_in_value_semantics_module(file string) bool {
	mut st := tc.ownership_state()
	if cached := st.value_semantics_files[file] {
		return cached
	}
	source := tc.a.cached_header_sources[file] or { file }
	root := tc.memo_vmod_root_for_file(tc.a.real_source_path(source))
	mut marked := false
	if root.len > 0 && root != tc.shadow_diagnostic_root {
		if cached := st.value_semantics_roots[root] {
			marked = cached
		} else {
			manifest_path := os.join_path(root, 'v.mod')
			if os.is_file(manifest_path) {
				if manifest := vmod.from_file(manifest_path) {
					marked = manifest.value_semantics
				}
			}
			st.value_semantics_roots[root] = marked
		}
	}
	st.value_semantics_files[file] = marked
	return marked
}

// ownership_fn_decl_file returns the file that declares `node`. A generic specialization keeps
// the position of its declaration, wherever the checker visits it from.
fn (tc &TypeChecker) ownership_fn_decl_file(node flat.Node) string {
	if file := tc.a.source_files[int(node.pos.id)] {
		return file.name
	}
	return tc.cur_file
}

// Cleanup snapshots belong to a declaration, while call summaries belong to its
// qualified name. Backend overrides can share a name but have different locals.
fn (tc &TypeChecker) ownership_drop_source_file() string {
	if tc.valid_node_id(flat.NodeId(tc.cur_fn_node_id)) {
		return tc.ownership_fn_decl_file(tc.a.nodes[tc.cur_fn_node_id])
	}
	return tc.cur_file
}

// ownership_fn_keeps_value_semantics reports whether the checker gave the body of `node` V's
// value semantics (see ownership_file_keeps_value_semantics). Lowering then treats the body
// like a `@[manualfree]` one and inserts no ownership cleanup into it.
pub fn (tc &TypeChecker) ownership_fn_keeps_value_semantics(node flat.Node) bool {
	return tc.ownership != unsafe { nil } && tc.ownership.library_file_ids[int(node.pos.id)]
}

// ownership_enter_nested_library_body keeps a function literal or lambda inside a library
// body in that body's value semantics; ownership_end_fn leaves it again.
fn (mut tc TypeChecker) ownership_enter_nested_library_body() bool {
	if tc.ownership == unsafe { nil } || tc.ownership.library_body_depth == 0 {
		return false
	}
	mut st := tc.ownership_state()
	st.library_body_depth++
	return true
}

fn (tc &TypeChecker) ownership_effects_disabled() bool {
	return tc.ownership_checks_suppressed()
		|| (tc.ownership != unsafe { nil } && !tc.ownership.path_active)
}

fn (mut tc TypeChecker) ownership_begin_suppressed_checks() {
	mut st := tc.ownership_state()
	st.suppressed_checks++
}

fn (mut tc TypeChecker) ownership_end_suppressed_checks() {
	mut st := tc.ownership_state()
	if st.suppressed_checks > 0 {
		st.suppressed_checks--
	}
}

fn (mut tc TypeChecker) ownership_should_defer_aggregate_consumption(lhs_id flat.NodeId, op flat.Op) bool {
	if op != .assign {
		return false
	}
	lhs_name := tc.ownership_lhs_name(lhs_id)
	return lhs_name.len > 0 && lhs_name != '_'
}

fn (mut tc TypeChecker) ownership_begin_defer_aggregate_consumption(rhs_id flat.NodeId) {
	mut ids := []flat.NodeId{}
	tc.ownership_collect_deferred_aggregate_ids(rhs_id, mut ids)
	if ids.len == 0 {
		return
	}
	mut st := tc.ownership_state()
	for id in ids {
		key := int(id)
		st.deferred_aggregate_consumption[key] =
			(st.deferred_aggregate_consumption[key] or { 0 }) + 1
	}
}

fn (mut tc TypeChecker) ownership_end_defer_aggregate_consumption(rhs_id flat.NodeId) {
	mut ids := []flat.NodeId{}
	tc.ownership_collect_deferred_aggregate_ids(rhs_id, mut ids)
	if ids.len == 0 {
		return
	}
	mut st := tc.ownership_state()
	for id in ids {
		key := int(id)
		count := st.deferred_aggregate_consumption[key] or { 0 }
		if count <= 1 {
			st.deferred_aggregate_consumption.delete(key)
		} else {
			st.deferred_aggregate_consumption[key] = count - 1
		}
	}
}

fn (mut tc TypeChecker) ownership_check_node_with_deferred_aggregate_consumption(expr_id flat.NodeId) {
	tc.ownership_begin_defer_aggregate_consumption(expr_id)
	tc.check_node(expr_id)
	tc.ownership_end_defer_aggregate_consumption(expr_id)
}

fn (mut tc TypeChecker) ownership_check_node_with_aggregate_consumption_mode(expr_id flat.NodeId, should_defer bool) {
	if should_defer {
		tc.ownership_check_node_with_deferred_aggregate_consumption(expr_id)
		return
	}
	tc.check_node(expr_id)
}

fn (mut tc TypeChecker) ownership_check_node_with_expected_context_and_aggregate_consumption_mode(expr_id flat.NodeId, expected Type, should_defer bool) {
	if should_defer {
		tc.ownership_begin_defer_aggregate_consumption(expr_id)
		tc.check_node_with_expected_context(expr_id, expected)
		tc.ownership_end_defer_aggregate_consumption(expr_id)
		return
	}
	tc.check_node_with_expected_context(expr_id, expected)
}

fn (mut tc TypeChecker) ownership_should_defer_call_arg_aggregate_consumption(node flat.Node, info CallInfo, child_idx int) bool {
	if child_idx <= 0 || child_idx >= node.children_count {
		return false
	}
	if tc.a.child_node(&node, child_idx).kind == .field_init {
		return true
	}
	param_idx := tc.ownership_call_arg_decl_param_idx(info, child_idx)
	type_param_idx := param_idx + tc.ownership_call_arg_shift(node, info)
	arg_id := tc.call_arg_value(tc.a.child(&node, child_idx))
	variadic_elem_idx := tc.ownership_call_arg_variadic_elem_idx(info, type_param_idx, arg_id)
	expected := tc.ownership_call_arg_expected_type(info, type_param_idx, variadic_elem_idx)
	return expected !is Void && expected !is Pointer
}

fn (tc &TypeChecker) ownership_aggregate_consumption_deferred(id flat.NodeId) bool {
	if tc.ownership == unsafe { nil } {
		return false
	}
	return int(id) in tc.ownership.deferred_aggregate_consumption
}

fn (tc &TypeChecker) ownership_collect_deferred_aggregate_ids(expr_id flat.NodeId, mut ids []flat.NodeId) {
	id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.array_literal, .array_init, .map_init, .struct_init, .assoc {
			ids << id
			tc.ownership_collect_deferred_aggregate_child_ids(node, mut ids)
		}
		.if_expr {
			if node.children_count > 1 {
				tc.ownership_collect_deferred_aggregate_ids(tc.branch_tail_expr_id(tc.a.child(&node, 1)), mut ids)
			}
			if node.children_count > 2 {
				tc.ownership_collect_deferred_aggregate_ids(tc.branch_tail_expr_id(tc.a.child(&node, 2)), mut ids)
			}
		}
		.match_stmt {
			for i in 1 .. node.children_count {
				branch_id := tc.a.child(&node, i)
				if !tc.valid_node_id(branch_id) {
					continue
				}
				if tc.a.nodes[int(branch_id)].kind == .match_branch {
					tc.ownership_collect_deferred_aggregate_ids(tc.branch_tail_expr_id(branch_id), mut ids)
				}
			}
		}
		.or_expr {
			if node.children_count >= 2 && node.value !in ['!', '?'] {
				tc.ownership_collect_deferred_aggregate_ids(tc.branch_tail_expr_id(tc.a.child(&node, 1)), mut ids)
			}
		}
		else {}
	}
}

fn (tc &TypeChecker) ownership_collect_deferred_aggregate_child_ids(node flat.Node, mut ids []flat.NodeId) {
	match node.kind {
		.array_literal, .map_init {
			for i in 0 .. node.children_count {
				tc.ownership_collect_deferred_aggregate_ids(tc.a.child(&node, i), mut ids)
			}
		}
		.array_init, .struct_init, .assoc {
			for i in 0 .. node.children_count {
				child_id := tc.a.child(&node, i)
				child := tc.a.nodes[int(child_id)]
				if child.kind == .field_init && child.children_count > 0 {
					tc.ownership_collect_deferred_aggregate_ids(tc.a.child(&child, 0), mut ids)
				} else if child.kind != .field_init {
					tc.ownership_collect_deferred_aggregate_ids(child_id, mut ids)
				}
			}
		}
		else {}
	}
}

fn (mut tc TypeChecker) ownership_reset() {
	tc.ownership = new_ownership_state()
}

fn (mut tc TypeChecker) ownership_push_scope() {
	if tc.ownership_checks_suppressed() {
		return
	}
	mut st := tc.ownership_state()
	mut is_fn_scope := st.cur_fn.len > 0
	for i := st.scope_frames.len; i > 0; i-- {
		if st.scope_frames[i - 1].cur_fn == st.cur_fn {
			is_fn_scope = false
			break
		}
	}
	st.scope_frames << OwnershipScopeFrame{
		cur_fn:      st.cur_fn
		is_fn_scope: is_fn_scope
		names:       map[string]OwnershipNameSnapshot{}
		decl_order:  []string{}
		defer_stmts: []flat.NodeId{}
	}
}

fn (mut tc TypeChecker) ownership_mark_scope_node(id flat.NodeId) {
	if tc.ownership_checks_suppressed() {
		return
	}
	mut st := tc.ownership_state()
	if st.scope_frames.len > 0 {
		st.scope_frames[st.scope_frames.len - 1].scope_id = id
	}
}

fn (mut tc TypeChecker) ownership_check_defer_stmt(id flat.NodeId, node flat.Node) {
	if tc.ownership_effects_disabled() {
		tc.check_defer_body_at_lexical_unsafe_context(id, node)
		return
	}
	frame := tc.ownership_snapshot_frame()
	tc.ownership_begin_suppressed_checks()
	tc.check_defer_body_at_lexical_unsafe_context(id, node)
	tc.ownership_end_suppressed_checks()
	tc.ownership_restore_frame(frame)
	tc.ownership_register_defer_stmt(id)
}

fn (mut tc TypeChecker) ownership_register_defer_stmt(id flat.NodeId) {
	if tc.ownership_checks_suppressed() {
		return
	}
	defer_is_function := tc.valid_node_id(id) && tc.a.nodes[int(id)].value == 'function'
	mut st := tc.ownership_state()
	if st.scope_frames.len == 0 {
		return
	}
	mut scope_idx := st.scope_frames.len - 1
	if defer_is_function && st.cur_fn.len > 0 {
		for i := st.scope_frames.len; i > 0; i-- {
			idx := i - 1
			if st.scope_frames[idx].cur_fn != st.cur_fn {
				break
			}
			scope_idx = idx
		}
	}
	st.scope_frames[scope_idx].defer_stmts << id
	mut lexical_scopes := []OwnershipLexicalScope{}
	mut scope := tc.cur_scope
	for scope != unsafe { nil } {
		lexical_scopes << OwnershipLexicalScope{
			scope:    scope
			lifetime: scope.lifetime
		}
		scope = scope.parent
	}
	st.defer_lexical_scopes[int(id)] = lexical_scopes
}

// ownership_check_defer_body_at_exit checks a deferred body again at an exit. A name in it
// means the binding that is visible where the `defer` is written, not the `err` of an `or`
// block or another local around the exit. A `defer(fn)` can outlive its block, so the check
// uses the innermost scope around the `defer` that is still open.
fn (mut tc TypeChecker) ownership_check_defer_body_at_exit(id flat.NodeId, node flat.Node) {
	exit_scope := tc.cur_scope
	st := tc.ownership_state()
	if lexical_scopes := st.defer_lexical_scopes[int(id)] {
		tc.cur_scope = ownership_open_lexical_scope(lexical_scopes, exit_scope)
	}
	tc.check_defer_body_at_lexical_unsafe_context(id, node)
	tc.cur_scope = exit_scope
}

fn ownership_open_lexical_scope(lexical_scopes []OwnershipLexicalScope, exit_scope &Scope) &Scope {
	for lexical in lexical_scopes {
		// Only the local pointer is reassigned; the scopes remain read-only.
		mut scope := unsafe { &Scope(exit_scope) }
		for scope != unsafe { nil } {
			if voidptr(scope) == voidptr(lexical.scope) && scope.lifetime == lexical.lifetime {
				return scope
			}
			scope = scope.parent
		}
	}
	return unsafe { &Scope(exit_scope) }
}

fn (mut tc TypeChecker) ownership_run_scope_defers() {
	if tc.ownership_checks_suppressed() {
		return
	}
	mut defer_stmts := []flat.NodeId{}
	{
		mut st := tc.ownership_state()
		if st.scope_frames.len == 0 {
			return
		}
		scope_idx := st.scope_frames.len - 1
		defer_stmts = st.scope_frames[scope_idx].defer_stmts.clone()
		st.scope_frames[scope_idx].defer_stmts = []flat.NodeId{}
	}
	for i := defer_stmts.len; i > 0; i-- {
		defer_id := defer_stmts[i - 1]
		if !tc.valid_node_id(defer_id) {
			continue
		}
		defer_node := tc.a.nodes[int(defer_id)]
		tc.ownership_check_defer_body_at_exit(defer_id, defer_node)
	}
}

// ownership_live_drop_entries_after_return_defers checks the defers that run at a return
// and returns the drops that are still live after them. The defers run before those
// drops, so a local that a defer moves (`conn.s = saved`) is not dropped there too.
fn (mut tc TypeChecker) ownership_live_drop_entries_after_return_defers() []OwnershipDropEntry {
	if tc.ownership_checks_suppressed() {
		return tc.ownership_live_drop_entries()
	}
	st := tc.ownership_state()
	cur_fn := st.cur_fn
	if cur_fn.len == 0 {
		return tc.ownership_live_drop_entries()
	}
	mut defer_stmts := []flat.NodeId{}
	for scope_idx := st.scope_frames.len; scope_idx > 0; scope_idx-- {
		scope := st.scope_frames[scope_idx - 1]
		if scope.cur_fn != cur_fn {
			continue
		}
		for i := scope.defer_stmts.len; i > 0; i-- {
			defer_stmts << scope.defer_stmts[i - 1]
		}
	}
	if defer_stmts.len == 0 {
		return tc.ownership_live_drop_entries()
	}
	frame := tc.ownership_snapshot_frame()
	for defer_id in defer_stmts {
		if !tc.valid_node_id(defer_id) {
			continue
		}
		defer_node := tc.a.nodes[int(defer_id)]
		tc.ownership_check_defer_body_at_exit(defer_id, defer_node)
	}
	entries := tc.ownership_live_drop_entries()
	tc.ownership_restore_frame(frame)
	return entries
}

fn (mut tc TypeChecker) ownership_pop_scope() {
	if tc.ownership_checks_suppressed() {
		return
	}
	mut frame := OwnershipScopeFrame{}
	mut fn_entries := []OwnershipDropEntry{}
	{
		st := tc.ownership_state()
		if st.scope_frames.len == 0 {
			return
		}
		if st.scope_frames[st.scope_frames.len - 1].is_fn_scope {
			// Collect while the function scope still identifies its declared locals.
			fn_entries = tc.ownership_live_drop_entries()
		}
	}
	{
		mut st := tc.ownership_state()
		frame = st.scope_frames.pop()
	}
	tc.ownership_check_thread_scope_exit(frame)
	if frame.is_fn_scope {
		entries := fn_entries
		if entries.len > 0 {
			mut st := tc.ownership_state()
			st.own_drop_records()
			st.drop_at_fn_exit['${frame.cur_fn}\x01${tc.ownership_drop_source_file()}'] = entries
			tc.ownership_note_drop_types(frame.cur_fn, entries)
		}
	} else {
		tc.ownership_record_scope_drops(frame)
	}
	for name, snap in frame.names {
		tc.ownership_release_borrower(name)
		mut st := tc.ownership_state()
		mut saved_children := map[string]OwnershipKeySnapshot{}
		for child in snap.children {
			saved_children[child.name] = child
		}
		mut child_names := tc.ownership_child_state_keys(name)
		for child in snap.children {
			if child.name !in child_names {
				child_names << child.name
			}
		}
		child_names.sort()
		for child_name in child_names {
			child := saved_children[child_name] or {
				st.owned_vars.delete(child_name)
				st.owned_var_types.delete(child_name)
				st.moved_vars.delete(child_name)
				continue
			}
			if child.had_owned {
				st.owned_vars[child_name] = child.owned_pos
			} else {
				st.owned_vars.delete(child_name)
			}
			if child.had_type {
				st.owned_var_types.set_id(child_name, child.type_name)
			} else {
				st.owned_var_types.delete(child_name)
			}
			if child.had_moved {
				st.moved_vars[child_name] = child.moved
			} else {
				st.moved_vars.delete(child_name)
			}
		}
		if snap.had_owned {
			st.owned_vars[name] = snap.owned_pos
		} else {
			st.owned_vars.delete(name)
		}
		if snap.had_type {
			st.owned_var_types.set_id(name, snap.type_name)
		} else {
			st.owned_var_types.delete(name)
		}
		if snap.had_moved {
			st.moved_vars[name] = snap.moved
		} else {
			st.moved_vars.delete(name)
		}
		if snap.had_fn {
			st.ownership_fn_value_vars[name] = snap.fn_name
		} else {
			st.ownership_fn_value_vars.delete(name)
		}
		if snap.had_pointer_alias {
			st.pointer_index_aliases[name] = snap.pointer_alias
		} else {
			st.pointer_index_aliases.delete(name)
		}
		for saved in snap.borrows {
			mut borrows := st.borrowed_vars[saved.var_name] or { []BorrowInfo{} }
			borrows << saved.borrow
			st.borrowed_vars[saved.var_name] = borrows
		}
	}
}

fn (mut tc TypeChecker) ownership_record_scope_drops(frame OwnershipScopeFrame) {
	if int(frame.scope_id) < 0 || frame.cur_fn.len == 0 {
		return
	}
	scope_node := tc.a.node(frame.scope_id)
	if scope_node.kind == .block && scope_node.value == 'unsafe'
		&& !tc.is_statement_node(frame.scope_id) {
		// Unsafe expression blocks are emitted inline and do not consume a codegen
		// scope-drop slot. Counting them shifts every later lexical scope.
		return
	}
	if scope_node.kind == .block && scope_node.value == 'comma_exprs'
		&& tc.ownership_comma_exprs_is_inline_value_list(frame.scope_id) {
		// The values of a multi-value `if` branch (`x, y`) are flattened into the
		// branch by the transformer, and `a, b` in an `or` block of a multi-value
		// assignment is a value list; cgen emits no block for either, so they do not
		// consume a codegen scope-drop slot. A multi-value `match` branch keeps them
		// in their own block.
		return
	}
	if scope_node.kind == .block && tc.direct_parent_kind(frame.scope_id) == .defer_stmt {
		// The root defer block is emitted inline by cgen each time the defer runs. It
		// does not consume a scope-drop slot; nested blocks still do.
		return
	}
	if tc.comptime_for_body_depth > 0 {
		return
	}
	mut st := tc.ownership_state()
	st.own_drop_records()
	index := st.drop_scope_counts[frame.cur_fn] or { 0 }
	st.drop_scope_counts[frame.cur_fn] = index + 1
	mut entries := []OwnershipDropEntry{}
	for i := frame.decl_order.len; i > 0; i-- {
		name := frame.decl_order[i - 1]
		if entry := tc.ownership_live_drop_entry_in_scope(name, true) {
			entries << entry
		} else if tc.autofree_mode && st.moved_assoc_base_owners.len > 0 {
			if move := st.moved_vars[name] {
				tc.ownership_delayed_assoc_drops(name, move, mut entries)
			}
		}
	}
	if entries.len > 0 {
		st.drop_at_scope_exit['${frame.cur_fn}\x01${tc.ownership_drop_source_file()}\x01${index}'] = entries
		tc.ownership_note_drop_types(frame.cur_fn, entries)
	}
}

// ownership_comma_exprs_is_inline_value_list reports whether the `comma_exprs`
// block `id` holds the values of an `if` branch or of an `or { x, y }` fallback,
// which are emitted inline without a block of their own.
fn (tc &TypeChecker) ownership_comma_exprs_is_inline_value_list(id flat.NodeId) bool {
	parent_id := tc.direct_parent_id(id)
	if !tc.valid_node_id(parent_id) || tc.a.node(parent_id).kind != .block {
		return false
	}
	parent_kind := tc.direct_parent_kind(parent_id)
	return parent_kind == .if_expr || parent_kind == .or_expr
}

fn (mut tc TypeChecker) ownership_live_drop_entry(name string) ?OwnershipDropEntry {
	return tc.ownership_live_drop_entry_in_scope(name, tc.ownership_decl_frame_index(name) >= 0)
}

// ownership_live_drop_entry_in_scope builds the destructor of a still-owned binding.
// `declared_local` is set for bindings declared in the function body. Parameters keep
// their previous cleanup: callers do not yet give every by-value aggregate argument,
// such as a receiver read through a pointer or a `mut` parameter, its own storage.
fn (mut tc TypeChecker) ownership_live_drop_entry_in_scope(name string, declared_local bool) ?OwnershipDropEntry {
	if name == '' || name.contains('.') || name.contains('[') {
		return none
	}
	st := tc.ownership_state()
	if name !in st.owned_vars || name in st.moved_vars {
		return none
	}
	type_name := st.owned_var_types.type_id(name) or { return none }
	target := tc.ownership_owned_storage_drop_target(type_name, declared_local) or { return none }
	return OwnershipDropEntry{
		map_fallback:     tc.ownership_map_fallback_index(st.owned_vars[name])
		name:             name
		type_name:        target.type_name
		optional_wrapper: target.optional_wrapper
		moved_paths:      tc.ownership_moved_drop_paths(name, st.moved_vars)
		escaped_paths:    tc.ownership_target_escaped_paths(target, name, st.owned_vars[name] or {
			flat.NodeId(-1)
		})
	}
}

// ownership_moved_drop_paths lists the moved projections below `root`, relative to it.
// Strict ownership keeps them out of the root's scope destructor; autofree clones field
// reads instead and keeps its whole-value cleanup.
fn (tc &TypeChecker) ownership_moved_drop_paths(root string, moved_vars map[string]MovedVar) []string {
	if tc.autofree_mode || moved_vars.len == 0 {
		return []string{}
	}
	mut paths := []string{}
	for moved_name, _ in moved_vars {
		if ownership_storage_key_is_descendant(moved_name, root) {
			paths << moved_name[root.len..]
		}
	}
	if paths.len > 1 {
		paths.sort()
	}
	return paths
}

// ownership_target_escaped_paths returns the projections of an owning struct or array
// local that its function uses as values. Field and element moves are only partly
// recorded (branches, `or` blocks, returns, struct literals, array fields), so the
// strict-ownership drop leaves every such projection to whoever received it. This can
// leak a field the body only cloned, but never releases storage that left the local.
fn (mut tc TypeChecker) ownership_target_escaped_paths(target OwnershipDropTarget, name string, decl_pos flat.NodeId) []string {
	if !target.local_aggregate {
		return []string{}
	}
	fn_id := tc.cur_fn_node_id
	if !tc.valid_node_id(flat.NodeId(fn_id)) {
		// Without a body to inspect, keep the local alive rather than guess.
		return ['']
	}
	mut st := tc.ownership_state()
	if st.projection_escape_fn != fn_id {
		mut scan := OwnershipEscapeScan{}
		tc.ownership_scan_projection_escapes(flat.NodeId(fn_id), true, mut scan)
		st.projection_escape_fn = fn_id
		st.projection_escapes = scan
	}
	scan := &st.projection_escapes
	mut paths := (scan.escapes[name] or { []string{} }).clone()
	decl_ids := scan.decl_ids[name] or { []int{} }
	if int(decl_pos) in decl_ids {
		paths << scan.escapes['${int(decl_pos)}\x01${name}'] or { []string{} }
	} else {
		// A reassigned or otherwise unmatched binding takes every same-named declaration's uses.
		for decl_id in decl_ids {
			paths << scan.escapes['${decl_id}\x01${name}'] or { []string{} }
		}
	}
	return paths
}

// ownership_projection_root_path splits a selector/index chain such as `b.tags[i].x`
// into its root local (`b`) and the projection (`.tags[i].x`). Index values are
// normalized to `[i]` and ranges to `[..]`. A non-local root returns an empty name.
fn (tc &TypeChecker) ownership_projection_root_path(id flat.NodeId) (string, string) {
	mut parts := []string{}
	mut cur := id
	for tc.valid_node_id(cur) {
		node := tc.a.nodes[int(cur)]
		match node.kind {
			.ident {
				mut path := ''
				for i := parts.len - 1; i >= 0; i-- {
					path += parts[i]
				}
				return node.value, path
			}
			.paren {
				if node.children_count == 0 {
					break
				}
				cur = tc.a.child(&node, 0)
			}
			.selector {
				if node.children_count == 0 || node.value.len == 0 {
					break
				}
				parts << '.${node.value}'
				cur = tc.a.child(&node, 0)
			}
			.index {
				if node.children_count == 0 {
					break
				}
				is_range := node.value == 'range' || (node.children_count > 1
					&& tc.a.nodes[int(tc.a.child(&node, 1))].kind == .range)
				parts << if is_range { '[..]' } else { '[i]' }
				cur = tc.a.child(&node, 0)
			}
			else {
				break
			}
		}
	}
	return '', ''
}

// ownership_scan_projection_escapes records, per root local, the projections that
// `id` uses as values. `value` is false where the projection is only read in place: a
// selector or index base, a comparison or arithmetic operand, an interpolation with
// literal text or several parts, an assignment target, or a `&` call argument. A builtin `string` method receiver is
// recorded with a trailing `!`, so cleanup can keep borrowing receivers releasable, and
// a stored address with a leading `&`.
fn (tc &TypeChecker) ownership_scan_projection_escapes(id flat.NodeId, value bool, mut out OwnershipEscapeScan) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.decl_assign {
			lhs_ids := tc.multi_assign_lhs_ids(node)
			for i in lhs_ids.len .. node.children_count {
				tc.ownership_scan_projection_escapes(tc.a.child(&node, i), true, mut out)
			}
			for lhs_id in lhs_ids {
				if tc.valid_node_id(lhs_id) && tc.a.nodes[int(lhs_id)].kind == .ident {
					ownership_escape_scan_declare(mut out, tc.a.nodes[int(lhs_id)].value,
						int(lhs_id))
				} else {
					tc.ownership_scan_projection_escapes(lhs_id, false, mut out)
				}
			}
		}
		.block, .if_expr, .for_stmt, .for_in_stmt, .match_branch, .fn_literal, .lambda_expr,
		.or_expr, .select_branch, .comptime_if, .comptime_for, .lock_expr, .defer_stmt {
			mark := out.undo.len
			for i in 0 .. node.children_count {
				tc.ownership_scan_projection_escapes(tc.a.child(&node, i), true, mut out)
			}
			ownership_escape_scan_restore(mut out, mark)
		}
		.selector, .index {
			root, path := tc.ownership_projection_root_path(id)
			if root.len > 0 {
				if value {
					ownership_add_projection_escape(mut out, root, path)
				}
				tc.ownership_scan_projection_chain_indexes(id, mut out)
				return
			}
			for i in 0 .. node.children_count {
				tc.ownership_scan_projection_escapes(tc.a.child(&node, i), false, mut out)
			}
		}
		.call {
			if node.children_count == 0 {
				return
			}
			callee_id := tc.a.child(&node, 0)
			callee := tc.a.nodes[int(callee_id)]
			if callee.kind == .selector && callee.children_count > 0 {
				receiver_id := tc.a.child(&callee, 0)
				root, path := tc.ownership_projection_root_path(receiver_id)
				if root.len > 0 && path.len > 0 {
					marker := if callee.value.contains('unsafe') { '' } else { '!' }
					ownership_add_projection_escape(mut out, root, path + marker)
					tc.ownership_scan_projection_chain_indexes(receiver_id, mut out)
				} else {
					tc.ownership_scan_projection_escapes(receiver_id, false, mut out)
				}
			} else {
				tc.ownership_scan_projection_escapes(callee_id, false, mut out)
			}
			for i in 1 .. node.children_count {
				arg_id := tc.a.child(&node, i)
				arg := tc.a.nodes[int(arg_id)]
				if arg.kind == .prefix && arg.op == .amp && arg.children_count > 0 {
					// The callee borrows a `&` argument for the duration of the call.
					tc.ownership_scan_projection_escapes(tc.a.child(&arg, 0), false, mut out)
				} else {
					tc.ownership_scan_projection_escapes(arg_id, true, mut out)
				}
			}
		}
		.infix {
			for i in 0 .. node.children_count {
				// `array << value` stores the right operand; other operators read in place.
				operand_value := node.op == .left_shift && i == 1
				tc.ownership_scan_projection_escapes(tc.a.child(&node, i), operand_value, mut out)
			}
		}
		.prefix {
			if node.children_count == 0 {
				return
			}
			operand_id := tc.a.child(&node, 0)
			if node.op == .amp {
				root, path := tc.ownership_projection_root_path(operand_id)
				if value && root.len > 0 {
					// A stored address of the local or of one of its fields outlives the drop.
					ownership_add_projection_escape(mut out, root, '&' + path)
				}
			}
			tc.ownership_scan_projection_escapes(operand_id, false, mut out)
		}
		.string_interp {
			// An interpolation with one part and no literal text lowers to that part itself.
			sole_part := value && node.children_count == 1
			for i in 0 .. node.children_count {
				tc.ownership_scan_projection_escapes(tc.a.child(&node, i), sole_part, mut out)
			}
		}
		.is_expr, .in_expr, .typeof_expr, .sizeof_expr, .offsetof_expr {
			for i in 0 .. node.children_count {
				tc.ownership_scan_projection_escapes(tc.a.child(&node, i), false, mut out)
			}
		}
		.assign, .selector_assign, .index_assign, .match_stmt {
			// The assignment target and the match subject are read in place.
			for i in 0 .. node.children_count {
				tc.ownership_scan_projection_escapes(tc.a.child(&node, i), i > 0, mut out)
			}
		}
		.paren, .cast_expr, .as_expr {
			for i in 0 .. node.children_count {
				tc.ownership_scan_projection_escapes(tc.a.child(&node, i), value, mut out)
			}
		}
		else {
			for i in 0 .. node.children_count {
				tc.ownership_scan_projection_escapes(tc.a.child(&node, i), true, mut out)
			}
		}
	}
}

// ownership_scan_projection_chain_indexes scans the index expressions of a projection
// chain, such as `i` in `b.tags[i]`, which are read in place.
fn (tc &TypeChecker) ownership_scan_projection_chain_indexes(id flat.NodeId, mut out OwnershipEscapeScan) {
	mut cur := id
	for tc.valid_node_id(cur) {
		node := tc.a.nodes[int(cur)]
		if node.kind !in [.selector, .index, .paren] || node.children_count == 0 {
			return
		}
		if node.kind == .index {
			for i in 1 .. node.children_count {
				tc.ownership_scan_projection_escapes(tc.a.child(&node, i), false, mut out)
			}
		}
		cur = tc.a.child(&node, 0)
	}
}

fn ownership_add_projection_escape(mut out OwnershipEscapeScan, root string, path string) {
	key := if decl_id := out.visible[root] { '${decl_id}\x01${root}' } else { root }
	mut paths := out.escapes[key] or { []string{} }
	if path !in paths {
		paths << path
		out.escapes[key] = paths
	}
}

// ownership_escape_scan_declare makes `name` refer to the declaration ident `decl_id`
// until the enclosing scope of the scan ends.
fn ownership_escape_scan_declare(mut out OwnershipEscapeScan, name string, decl_id int) {
	if prev := out.visible[name] {
		out.undo << OwnershipEscapeScanUndo{
			name: name
			prev: prev
			had:  true
		}
	} else {
		out.undo << OwnershipEscapeScanUndo{
			name: name
		}
	}
	out.visible[name] = decl_id
	mut ids := out.decl_ids[name] or { []int{} }
	ids << decl_id
	out.decl_ids[name] = ids
}

fn ownership_escape_scan_restore(mut out OwnershipEscapeScan, mark int) {
	for out.undo.len > mark {
		entry := out.undo.pop()
		if entry.had {
			out.visible[entry.name] = entry.prev
		} else {
			out.visible.delete(entry.name)
		}
	}
}

// Already-owned values must release nested sum pointer storage even when the payload
// has no custom Drop method. This does not change which values are owned.
fn (tc &TypeChecker) ownership_owned_storage_drop_target_for_type_name(type_name_id u32) ?OwnershipDropTarget {
	return tc.ownership_owned_storage_drop_target(type_name_id, true)
}

// ownership_owned_storage_drop_target selects the destructor of an owned binding.
// `local_aggregate` enables strict-ownership cleanup of owning struct and array locals.
fn (tc &TypeChecker) ownership_owned_storage_drop_target(type_name_id u32, local_aggregate bool) ?OwnershipDropTarget {
	if target := tc.ownership_drop_target_for_type_name(type_name_id) {
		return target
	}
	if tc.ownership == unsafe { nil } || type_name_id == 0 {
		return none
	}
	// Autofree also releases builtin storage and aggregate fields without an explicit
	// destructor. This helper is only queried after a binding has become an owner.
	if tc.autofree_mode && tc.ownership_type_requires_destruction(tc.parse_type(type_name_id)) {
		return OwnershipDropTarget{
			type_name: type_name_id
		}
	}
	// Strict ownership releases owning structs and arrays, such as a struct with a string
	// field, like the owned strings they contain. Moved fields are excluded by the entry.
	if local_aggregate && !tc.autofree_mode {
		typ := tc.parse_type(type_name_id)
		clean := unalias_type(typ)
		if (clean is Struct || clean is Array || clean is ArrayFixed)
			&& tc.ownership_type_requires_destruction(typ) {
			return OwnershipDropTarget{
				type_name:       type_name_id
				local_aggregate: true
			}
		}
	}
	mut seen := map[u32]bool{}
	if tc.ownership_owned_storage_contains_pointer_sum(tc.parse_type(type_name_id), 0, mut seen) {
		return OwnershipDropTarget{
			type_name: type_name_id
		}
	}
	return none
}

// ownership_owned_storage_contains_pointer_sum follows value storage only. Ordinary
// references remain borrowed; a sum payload's runtime owner bit controls its release.
fn (tc &TypeChecker) ownership_owned_storage_contains_pointer_sum(typ Type, depth int, mut seen map[u32]bool) bool {
	if depth > 64 { return false }
	match typ {
		Alias {
			return tc.ownership_owned_storage_contains_pointer_sum(typ.base_type, depth + 1, mut seen)
		}
		OptionType {
			return tc.ownership_owned_storage_contains_pointer_sum(typ.base_type, depth + 1, mut seen)
		}
		ResultType {
			return tc.ownership_owned_storage_contains_pointer_sum(typ.base_type, depth + 1, mut seen)
		}
		Array {
			return tc.ownership_owned_storage_contains_pointer_sum(typ.elem_type, depth + 1, mut seen)
		}
		ArrayFixed {
			return tc.ownership_owned_storage_contains_pointer_sum(typ.elem_type, depth + 1, mut seen)
		}
		Map {
			return tc.ownership_owned_storage_contains_pointer_sum(typ.key_type, depth + 1, mut seen)
				|| tc.ownership_owned_storage_contains_pointer_sum(typ.value_type, depth + 1, mut seen)
		}
		MultiReturn {
			for part in typ.types {
				if tc.ownership_owned_storage_contains_pointer_sum(part, depth + 1, mut seen) {
					return true
				}
			}
		}
		Struct {
			name_id := typ.source_type_id()
			if seen[name_id] { return false }
			seen[name_id] = true
			may_share := tc.struct_may_have_shared_fields(name_id)
			for field in tc.struct_fields_for_type(name_id) {
				if !(may_share && tc.struct_field_is_shared(name_id, field.name))
					&& tc.ownership_owned_storage_contains_pointer_sum(field.typ, depth + 1, mut seen) {
					return true
				}
			}
		}
		SumType {
			name_id := typ.source_type_id()
			if seen[name_id] { return false }
			seen[name_id] = true
			if tc.sum_escape_has_pointer_variant(typ) { return true }
			base_name := tc.sum_base_name(name_id)
			for variant in tc.sum_types.type_ids(base_name) or { []u32{} } {
				concrete := tc.concrete_sum_variant_name(name_id, variant)
				concrete_type := tc.parse_type(concrete)
				if unalias_type(concrete_type) is Pointer { return true }
				if tc.ownership_owned_storage_contains_pointer_sum(concrete_type, depth + 1, mut seen) {
					return true
				}
			}
		}
		else {}
	}
	return false
}

fn (tc &TypeChecker) ownership_type_name_has_drop(type_name_id u32) bool {
	if _ := tc.ownership_drop_target_for_type_name(type_name_id) {
		return true
	}
	return false
}

fn (tc &TypeChecker) ownership_drop_target_for_type_name(type_name_id u32) ?OwnershipDropTarget {
	if tc.ownership == unsafe { nil } || type_name_id == 0 {
		return none
	}
	mut clean_id := type_name_id
	if flat.source_type_shape(type_name_id).has(.pointer) {
		clean_id = flat.source_type_syntax(type_name_id).pointer_raw_base()
	}
	shape := flat.source_type_shape(clean_id)
	if shape.has(.option_type) && flat.source_type_syntax(clean_id).byte_len() > 1 {
		return OwnershipDropTarget{
			type_name: clean_id
		}
	}
	// A result owns both its successful payload and its failed IError. Preserve the
	// complete result type so code generation can destroy whichever branch is active.
	if shape.has(.result_type) && flat.source_type_syntax(clean_id).byte_len() > 1 {
		return OwnershipDropTarget{
			type_name: clean_id
		}
	}
	if target := tc.ownership_drop_target_for_direct_type_name(clean_id, false) {
		return target
	}
	return none
}

fn (tc &TypeChecker) ownership_drop_target_for_direct_type_name(type_name_id u32, optional_wrapper bool) ?OwnershipDropTarget {
	typ := tc.parse_type(type_name_id)
	if type_name_id != 0 && tc.ownership_type_requires_drop(typ) {
		return OwnershipDropTarget{
			type_name:        type_name_id
			optional_wrapper: optional_wrapper
		}
	}
	return tc.ownership_drop_target_for_resolved_type(typ, optional_wrapper, type_name_id)
}

fn (tc &TypeChecker) ownership_drop_target_for_resolved_type(typ Type, optional_wrapper bool, checked_name_id u32) ?OwnershipDropTarget {
	if typ is Alias {
		return tc.ownership_drop_target_for_resolved_type(typ.base_type, optional_wrapper, checked_name_id)
	}
	if typ is String {
		return OwnershipDropTarget{
			type_name:        typ.source_type_id()
			optional_wrapper: optional_wrapper
		}
	}
	if typ is OptionType {
		return OwnershipDropTarget{
			type_name:        Type(typ).source_type_id()
			optional_wrapper: optional_wrapper
		}
	}
	if typ is ResultType {
		return OwnershipDropTarget{
			type_name:        Type(typ).source_type_id()
			optional_wrapper: optional_wrapper
		}
	}
	type_name_id := typ.source_type_id()
	if type_name_id != checked_name_id && type_name_id != 0
		&& tc.ownership_type_requires_drop(tc.parse_type(type_name_id)) {
		return OwnershipDropTarget{
			type_name:        type_name_id
			optional_wrapper: optional_wrapper
		}
	}
	return none
}

// The cache distinguishes semantic variants that share a spelling, as the old kind/name key did.
fn ownership_drop_requirement_type_key(typ Type, name_id u32) u64 {
	kind := match typ {
		Void { u64(1) }
		Unknown { u64(2) }
		Primitive { u64(3) }
		String { u64(4) }
		Char { u64(5) }
		Rune { u64(6) }
		ISize { u64(7) }
		USize { u64(8) }
		Nil { u64(9) }
		None { u64(10) }
		Array { u64(11) }
		ArrayFixed { u64(12) }
		Channel { u64(13) }
		Map { u64(14) }
		Pointer { u64(15) }
		FnType { u64(16) }
		OptionType { u64(17) }
		ResultType { u64(18) }
		Struct { u64(19) }
		Interface { u64(20) }
		Enum { u64(21) }
		SumType { u64(22) }
		Alias { u64(23) }
		MultiReturn { u64(24) }
	}
	return (u64(name_id) << 5) | kind
}

// ownership_type_requires_drop reports whether `typ` has an explicit Drop
// implementation or contains a field that does.
pub fn (tc &TypeChecker) ownership_type_requires_drop(typ Type) bool {
	if tc.ownership == unsafe { nil } {
		return false
	}
	match typ {
		Alias, OptionType, ResultType, Array, ArrayFixed, Map, Interface, Struct, SumType {}
		else { return false }
	}
	// Only completed root queries are cached: a child DFS can omit Drop
	// implementations behind an ancestor already present in its visited set.
	name_id := typ.source_type_id()
	cacheable := typ !is Unknown && tc.fn_context.generic_params.len == 0
		&& !tc.type_text_has_generic_placeholder(name_id)
	key := ownership_drop_requirement_type_key(typ, name_id)
	if cacheable {
		if cached := tc.ownership.drop_requirements[tc.cur_module][key] {
			return cached
		}
		if !isnil(tc.storage_query_probe) {
			// The live checker is paused during observation. Read its completed
			// queries, and keep any new results in the observer's private map.
			base := tc.storage_query_probe.read_base
			if !isnil(base) && !isnil(base.ownership) {
				if cached := base.ownership.drop_requirements[tc.cur_module][key] {
					return cached
				}
			}
		}
	}
	mut names := []u32{}
	mut seen := map[u32]bool{}
	tc.ownership_collect_drop_type_names(typ, mut names, mut seen, true)
	result := names.len > 0
	if cacheable {
		mut st := tc.ownership
		st.drop_requirements[tc.cur_module][key] = result
	}
	return result
}

// ownership_type_requires_destruction reports whether dropping `typ` must release either
// builtin storage or a user-defined Drop value.
pub fn (tc &TypeChecker) ownership_type_requires_destruction(typ Type) bool {
	if tc.ownership == unsafe { nil } {
		return false
	}
	match typ {
		String, Array, Map, Interface, ResultType, SumType { return true }
		OptionType, Alias, ArrayFixed, Struct {
			mut seen := map[u32]bool{}
			return tc.ownership_type_requires_destruction_inner(typ, 0, mut seen)
		}
		else { return false }
	}
}

// check_ownership_map_assignment_key rejects borrowed map keys that cannot be cloned
// before map storage takes an independent ownership-bearing copy.
fn (mut tc TypeChecker) check_ownership_map_assignment_key(lhs_id flat.NodeId, op flat.Op) {
	if tc.ownership == unsafe { nil } || !tc.valid_node_id(lhs_id) {
		return
	}
	mut index_id := lhs_id
	for tc.valid_node_id(index_id) {
		wrapper := tc.a.nodes[int(index_id)]
		if wrapper.kind in [.selector, .paren, .expr_stmt, .cast_expr] && wrapper.children_count > 0 {
			index_id = tc.a.child(&wrapper, 0)
			continue
		}
		break
	}
	if !tc.valid_node_id(index_id) {
		return
	}
	lhs := tc.a.nodes[int(index_id)]
	if lhs.kind != .index || lhs.children_count < 2 {
		return
	}
	map_id := tc.a.child(&lhs, 0)
	tc.check_ownership_map_assignment_key(map_id, op)
	map_type := map_type_from_receiver(tc.resolve_type(map_id)) or { return }
	if map_type.key_type is String || !tc.ownership_type_requires_destruction(map_type.key_type) {
		return
	}
	key_id := tc.a.child(&lhs, 1)
	if tc.ownership_expr_creates_owned_value(key_id) {
		return
	}
	if bad_type := tc.ownership_default_clone_missing_method(map_type.key_type) {
		tc.record_error(.assignment_mismatch, 'cannot clone borrowed map key: `${bad_type}` requires ownership destruction but has no `clone()` method', key_id)
	}
}

// check_ownership_uncloneable_overlapping_map_assignment rejects a moved map-derived RHS
// whose dynamic storage may differ from the target at runtime. Without an independent clone,
// lowering cannot both preserve same-slot moves and destroy a distinct overwritten target.
fn (mut tc TypeChecker) check_ownership_uncloneable_overlapping_map_assignment(lhs_id flat.NodeId, rhs_id flat.NodeId, lhs_type Type, op flat.Op, pos flat.NodeId) {
	if tc.ownership == unsafe { nil } || !tc.ownership_lvalue_contains_map_index(lhs_id) {
		return
	}
	if op == .left_shift_assign && unalias_type(lhs_type) is Array {
		if bad_type := tc.ownership_default_clone_missing_method(lhs_type) {
			tc.record_error(.assignment_mismatch, 'cannot update owned map array value: `${bad_type}` requires ownership destruction but has no `clone()` method', pos)
		}
		return
	}
	if op != .assign || (!tc.ownership_expr_moves_storage(rhs_id, lhs_id)
		&& !tc.ownership_rhs_may_borrow_storage(rhs_id, lhs_id)) {
		return
	}
	if bad_type := tc.ownership_default_clone_missing_method(lhs_type) {
		tc.record_error(.assignment_mismatch, 'cannot move overlapping map storage: `${bad_type}` requires ownership destruction but has no `clone()` method', pos)
	}
}

fn (tc &TypeChecker) ownership_lvalue_contains_map_index(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind in [.paren, .expr_stmt, .cast_expr] && node.children_count > 0 {
		return tc.ownership_lvalue_contains_map_index(tc.a.child(&node, 0))
	}
	if node.kind == .selector && node.children_count > 0 {
		return tc.ownership_lvalue_contains_map_index(tc.a.child(&node, 0))
	}
	if node.kind != .index || node.children_count == 0 {
		return false
	}
	base_id := tc.a.child(&node, 0)
	if unwrap_pointer(tc.resolve_type(base_id)) is Map {
		return true
	}
	return tc.ownership_lvalue_contains_map_index(base_id)
}

fn (tc &TypeChecker) ownership_type_requires_destruction_inner(typ Type, depth int, mut seen map[u32]bool) bool {
	if tc.ownership == unsafe { nil } || depth > 64 {
		return false
	}
	match typ {
		String, Array, Map, Interface, ResultType, SumType {
			return true
		}
		OptionType {
			return tc.ownership_type_requires_destruction_inner(typ.base_type, depth + 1, mut seen)
		}
		Alias {
			return tc.ownership_type_requires_destruction_inner(typ.base_type, depth + 1, mut seen)
		}
		ArrayFixed {
			return tc.ownership_type_requires_destruction_inner(typ.elem_type, depth + 1, mut seen)
		}
		Struct {
			if tc.ownership_type_has_explicit_drop(typ.source_type_id()) {
				return true
			}
			// Any member of a union may be the one set, so only its own `free()` can drop it.
			if typ.source_type_id() in tc.unions {
				return false
			}
			if seen[typ.source_type_id()] {
				return false
			}
			seen[typ.source_type_id()] = true
			for field in tc.struct_fields_for_type(typ.source_type_id()) {
				if tc.ownership_type_requires_destruction_inner(field.typ, depth + 1, mut seen) {
					return true
				}
			}
		}
		else {}
	}

	return false
}

// ownership_default_clone_missing_method returns the first ownership-bearing type that a
// compiler-provided IClone implementation cannot clone safely.
pub fn (tc &TypeChecker) ownership_default_clone_missing_method(typ Type) ?string {
	if tc.ownership == unsafe { nil } || !tc.ownership_type_requires_destruction(typ) {
		return none
	}
	mut seen := map[u64]bool{}
	bad_type_id := tc.ownership_default_clone_missing_method_inner(typ, true, mut seen) or { return none }
	return flat.source_type_name(bad_type_id)
}

// ownership_autofree_drop_frees_own_fields reports whether, under autofree, the handwritten
// free() of `typ` reaches no reference and only frees the receiver's own value fields. A
// structural clone of such a struct duplicates everything its free() releases, so the copy
// and its source never release the same storage.
fn (tc &TypeChecker) ownership_autofree_drop_frees_own_fields(typ Struct) bool {
	if !tc.autofree_mode {
		return false
	}
	mut reach_seen := map[u32]bool{}
	if tc.ownership_type_reaches_reference(typ, mut reach_seen) {
		return false
	}
	if tc.ownership.temporaries_ready {
		if frees := tc.ownership.drop_frees_own_fields[typ.source_type_id()] {
			return frees
		}
	}
	mut drop_seen := map[u32]bool{}
	return tc.ownership_explicit_drop_frees_own_fields(typ, mut drop_seen)
}

fn (tc &TypeChecker) ownership_default_clone_missing_method_inner(typ Type, require_explicit_drop_clone bool, mut seen map[u64]bool) ?u32 {
	match typ {
		Alias {
			// Compiler-default clone lowering normalizes aliases before recursive method
			// dispatch, so only clone paths available on the underlying type are safe here.
			return tc.ownership_default_clone_missing_method_inner(typ.base_type, require_explicit_drop_clone, mut seen)
		}
		OptionType {
			return tc.ownership_default_clone_missing_method_inner(typ.base_type, require_explicit_drop_clone, mut seen)
		}
		ResultType {
			if bad := tc.ownership_default_clone_missing_method_inner(typ.base_type, require_explicit_drop_clone, mut seen) {
				return bad
			}
			return tc.ownership_default_clone_missing_ierror_method(true)
		}
		Array {
			return tc.ownership_default_clone_missing_method_inner(typ.elem_type, require_explicit_drop_clone, mut seen)
		}
		ArrayFixed {
			return tc.ownership_default_clone_missing_method_inner(typ.elem_type, require_explicit_drop_clone, mut seen)
		}
		Map {
			if bad := tc.ownership_default_clone_missing_method_inner(typ.key_type, require_explicit_drop_clone, mut seen) {
				return bad
			}
			return tc.ownership_default_clone_missing_method_inner(typ.value_type, require_explicit_drop_clone, mut seen)
		}
		Struct {
			name_id := typ.source_type_id()
			if tc.ownership_type_has_clone_method(typ) {
				return none
			}
			// A struct owning a custom resource (an explicit `Drop`) needs bespoke duplication
			// logic and so must opt into cloning via `IClone`. A plain-data struct with no
			// `Drop` is structurally cloneable whenever each of its owned fields is, matching
			// V's ordinary value-copy semantics; requiring `IClone` for it would reject code
			// that only ever copies such values.
			// In autofree, a handwritten free() that only frees the receiver's own value
			// fields (and reaches no reference) releases only what the default clone
			// duplicated, so such a struct is cloned structurally like plain data.
			if (!tc.autofree_mode || require_explicit_drop_clone)
				&& !tc.named_type_implements_marker(name_id, ownership_source_iclone)
				&& tc.ownership_type_has_explicit_drop(name_id)
				&& !tc.ownership_autofree_drop_frees_own_fields(typ) {
				return name_id
			}
			mut key := u64(name_id) << 1
			if require_explicit_drop_clone { key++ }
			if seen[key] {
				return none
			}
			seen[key] = true
			for field in tc.struct_fields_for_type(name_id) {
				if !tc.ownership_type_requires_destruction(field.typ) {
					continue
				}
				if bad := tc.ownership_default_clone_missing_method_inner(field.typ, require_explicit_drop_clone, mut seen) {
					return bad
				}
			}
			return none
		}
		SumType {
			if tc.ownership_type_has_clone_method(typ) {
				return none
			}
			name_id := typ.source_type_id()
			mut key := u64(name_id) << 1
			if require_explicit_drop_clone { key++ }
			if seen[key] {
				return none
			}
			seen[key] = true
			base := tc.sum_base_name(name_id)
			for variant_source_id_2 in tc.sum_types.type_ids(base) or { return name_id } {
				variant_source_id_5 := variant_source_id_2

				concrete_source_id := tc.concrete_sum_variant_name(name_id, variant_source_id_5)

				mut variant_type := tc.parse_type(concrete_source_id)
				mut require_variant_clone := require_explicit_drop_clone
				if tc.autofree_mode {
					clean_variant := unalias_type(variant_type)
					if clean_variant is Pointer {
						pointee := unalias_type(clean_variant.base_type)
						if pointee is Void || pointee is Unknown
							|| (pointee is Struct && flat.source_type_query(pointee.source_type_id()).has(.c_prefix)
								&& tc.struct_fields_for_type(pointee.source_type_id()).len == 0) {
							// An erased allocation has no known copy size. The sum needs
							// an explicit clone method that defines its pointer policy.
							return name_id
						}
						// An owned sum pointer gets an independent box when copied.
						// Its pointee must not duplicate a custom resource implicitly.
						variant_type = clean_variant.base_type
						require_variant_clone = true
					}
				}
				if !tc.ownership_type_requires_destruction(variant_type) {
					continue
				}
				if bad := tc.ownership_default_clone_missing_method_inner(variant_type, require_variant_clone, mut seen) {
					return bad
				}
			}
			return none
		}
		Interface {
			// An error is copied with the dynamic error clone, which keeps its concrete type.
			if is_ierror_type(typ) {
				return tc.ownership_default_clone_missing_ierror_method(true)
			}
			return typ.source_type_id()
		}
		else {
			return none
		}
	}
}

// ownership_ierror_clone_fields lists the fields that the dynamic IError clone duplicates in an
// error payload without a `clone()` method: strings, arrays, fixed arrays and options of such
// values, and plain structs made of them. Values that need no destruction and shared handles
// are copied as they are. Maps, interfaces, sums, unions and custom destructors require an
// explicit clone method.
pub fn (tc &TypeChecker) ownership_ierror_clone_fields(typ Type) ?[]string {
	if typ !is Struct || isnil(tc.ownership) || typ.source_type_id() in tc.unions
		|| tc.ownership_type_has_explicit_drop(typ.source_type_id()) {
		return none
	}
	name_id := typ.source_type_id()
	mut seen := map[u32]bool{}
	seen[name_id] = true
	mut names := []string{}
	for field in tc.struct_fields_for_type(name_id) {
		if field.is_embed && field.typ.source_type_id() in [ownership_source_error,
			ownership_source_builtin_error] {
			continue
		}
		// A shared field is a handle that the drop leaves alone, so the copy keeps it.
		if !tc.ownership_type_requires_destruction(field.typ)
			|| tc.struct_field_is_shared(name_id, field.name) {
			continue
		}
		if !tc.ownership_ierror_field_cloneable(field.typ, mut seen) {
			return none
		}
		names << field.name
	}
	if names.len == 0 {
		return none
	}
	return names
}

// ownership_ierror_field_cloneable reports whether a field of `typ` can be duplicated by
// ownership_ierror_clone_fields. `seen` holds the structs on the path from the error, so a
// struct that contains itself is rejected rather than checked forever.
fn (tc &TypeChecker) ownership_ierror_field_cloneable(typ Type, mut seen map[u32]bool) bool {
	if !tc.ownership_type_requires_destruction(typ) {
		return true
	}
	match typ {
		Alias {
			return tc.ownership_ierror_field_cloneable(typ.base_type, mut seen)
		}
		String {
			return true
		}
		Array {
			return tc.ownership_ierror_field_cloneable(typ.elem_type, mut seen)
		}
		ArrayFixed {
			return tc.ownership_ierror_field_cloneable(typ.elem_type, mut seen)
		}
		OptionType {
			return tc.ownership_ierror_field_cloneable(typ.base_type, mut seen)
		}
		Struct {
			name_id := typ.source_type_id()
			// A union member is not known to be the active one, so it cannot be cloned.
			if seen[name_id] || name_id in tc.unions || tc.ownership_type_has_explicit_drop(name_id) {
				return false
			}
			seen[name_id] = true
			for field in tc.struct_fields_for_type(name_id) {
				if tc.struct_field_is_shared(name_id, field.name) {
					continue
				}
				if !tc.ownership_ierror_field_cloneable(field.typ, mut seen) {
					return false
				}
			}
			// The same struct can be the type of more than one field.
			seen.delete(name_id)
			return true
		}
		else {
			return false
		}
	}
}

// ownership_default_clone_missing_ierror_method validates the failed branch shared by
// options and results. Plain builtin errors can be copied; destructible custom errors
// need a dynamic clone that preserves their concrete payload.
fn (tc &TypeChecker) ownership_default_clone_missing_ierror_method(allow_field_clone bool) ?u32 {
	for concrete_source_id_2 in tc.ierror_impl_names() {
		concrete_type := tc.parse_type(concrete_source_id_2)
		if !tc.ownership_type_requires_destruction(concrete_type)
			|| concrete_source_id_2 in [ownership_source_error, ownership_source_message_error,
				ownership_source_builtin_error, ownership_source_builtin_message_error] {
			continue
		}
		if !tc.ownership_ierror_has_compatible_clone_method(concrete_type)
			&& (!allow_field_clone || tc.ownership_ierror_clone_fields(concrete_type) == none) {
			return concrete_source_id_2
		}
	}
	return none
}

fn (tc &TypeChecker) ownership_ierror_has_compatible_clone_method(typ Type) bool {
	type_name := resolve_type_name_for_method(typ)
	if type_name == 0 {
		return false
	}
	method := tc.concrete_method_signature_key(type_name, 'clone') or { return false }
	return_type := tc.fn_ret_types[method] or { return false }
	actual_id := method_type_name(unwrap_pointer(return_type))
	expected_id := method_type_name(unwrap_pointer(typ))
	if actual_id == 0 || expected_id == 0 {
		return false
	}
	if actual_id == expected_id {
		return true
	}
	return flat.source_type_syntax(actual_id).unqualified() == flat.source_type_syntax(expected_id).unqualified()
}

fn (tc &TypeChecker) ownership_type_has_explicit_drop(type_name_id u32) bool {
	mut clean_id := type_name_id
	for {
		shape := flat.source_type_shape(clean_id)
		if !shape.has(.pointer) && !shape.has(.option_type) { break }
		clean_id = flat.source_type_syntax(clean_id).raw_base()
	}
	return clean_id in tc.ownership.drop_structs
		|| ownership_generic_base_type_name(clean_id) in tc.ownership.drop_structs
}

// ownership_drop_can_release reports whether dropping a value of type `owner` can release what
// a reference to a `target` points to: the `drop()` of `owner` itself may release anything, the
// one of a value that it contains only what that value holds or reaches through pointers.
fn (tc &TypeChecker) ownership_drop_can_release(owner Type, target Type) bool {
	mut names := []u32{}
	mut seen := map[u32]bool{}
	tc.ownership_collect_drop_type_names(owner, mut names, mut seen, false)
	if names.len == 0 {
		return false
	}
	clean := unalias_type(owner)
	if clean is Struct && tc.ownership_type_has_explicit_drop(clean.source_type_id()) {
		return true
	}
	target_id := unalias_type(target).source_type_id()
	for name_id in names {
		mut visited := map[u32]bool{}
		if tc.ownership_type_reaches(tc.parse_type(name_id), target_id, mut visited) {
			return true
		}
	}
	return false
}

// ownership_type_reaches reports whether a value of type `typ` is, holds or points to a value of
// the type `target_id`. An untyped pointer or an interface can point to any.
fn (tc &TypeChecker) ownership_type_reaches(typ Type, target_id u32, mut visited map[u32]bool) bool {
	clean := unalias_type(typ)
	id := clean.source_type_id()
	if id == target_id {
		return true
	}
	if visited[id] {
		return false
	}
	visited[id] = true
	match clean {
		Pointer {
			return unalias_type(clean.base_type) is Void
				|| tc.ownership_type_reaches(clean.base_type, target_id, mut visited)
		}
		OptionType {
			return tc.ownership_type_reaches(clean.base_type, target_id, mut visited)
		}
		ResultType {
			return tc.ownership_type_reaches(clean.base_type, target_id, mut visited)
		}
		Array {
			return tc.ownership_type_reaches(clean.elem_type, target_id, mut visited)
		}
		ArrayFixed {
			return tc.ownership_type_reaches(clean.elem_type, target_id, mut visited)
		}
		Channel {
			return tc.ownership_type_reaches(clean.elem_type, target_id, mut visited)
		}
		Map {
			return tc.ownership_type_reaches(clean.key_type, target_id, mut visited)
				|| tc.ownership_type_reaches(clean.value_type, target_id, mut visited)
		}
		Interface {
			return true
		}
		Struct {
			for field in tc.struct_fields_for_type(id) {
				if tc.ownership_type_reaches(field.typ, target_id, mut visited) {
					return true
				}
			}
			return false
		}
		SumType {
			for variant_id in tc.sum_types.type_ids(ownership_generic_base_type_name(id)) or { []u32{} } {
				if tc.ownership_type_reaches(tc.parse_type(variant_id), target_id, mut visited) {
					return true
				}
			}
			return false
		}
		else {
			return false
		}
	}
}

fn (tc &TypeChecker) ownership_collect_drop_type_names(typ Type, mut names []u32, mut seen map[u32]bool, first_only bool) {
	if first_only && names.len > 0 {
		return
	}
	match typ {
		Alias {
			tc.ownership_collect_drop_type_names(typ.base_type, mut names, mut seen, first_only)
		}
		OptionType {
			tc.ownership_collect_drop_type_names(typ.base_type, mut names, mut seen, first_only)
			tc.ownership_collect_drop_type_names(tc.parse_type(ownership_source_ierror), mut names, mut seen, first_only)
		}
		ResultType {
			tc.ownership_collect_drop_type_names(typ.base_type, mut names, mut seen, first_only)
			tc.ownership_collect_drop_type_names(tc.parse_type(ownership_source_ierror), mut names, mut seen, first_only)
		}
		Array {
			tc.ownership_collect_drop_type_names(typ.elem_type, mut names, mut seen, first_only)
		}
		ArrayFixed {
			tc.ownership_collect_drop_type_names(typ.elem_type, mut names, mut seen, first_only)
		}
		Map {
			tc.ownership_collect_drop_type_names(typ.key_type, mut names, mut seen, first_only)
			tc.ownership_collect_drop_type_names(typ.value_type, mut names, mut seen, first_only)
		}
		Interface {
			mut iface_name_id := typ.source_type_id()
			if iface_name_id !in tc.interface_names {
				qualified_id := tc.qualify_type_name(iface_name_id)
				if qualified_id in tc.interface_names {
					iface_name_id = qualified_id
				}
			}
			if seen[iface_name_id] {
				return
			}
			seen[iface_name_id] = true
			impls := if iface_name_id == ownership_source_ierror || iface_name_id == ownership_source_builtin_ierror {
				tc.ierror_impl_names()
			} else {
				tc.interface_impl_names(iface_name_id)
			}
			for concrete in impls {
				tc.ownership_collect_drop_type_names(tc.parse_type(concrete), mut names, mut seen, first_only)
			}
		}
		Struct {
			name_id := typ.source_type_id()
			if tc.ownership_type_has_explicit_drop(name_id) {
				if name_id !in names {
					names << name_id
				}
				syntax := flat.source_type_syntax(name_id)
				if syntax.application_valid() && flat.source_type_syntax(syntax.application_base()).unqualified() == ownership_source_arc {
					for arg in syntax.application_args() {
						tc.ownership_collect_drop_type_names(tc.parse_type(arg), mut names, mut seen, first_only)
					}
				}
				return
			}
			if seen[name_id] {
				return
			}
			seen[name_id] = true
			for field in tc.struct_fields_for_type(name_id) {
				tc.ownership_collect_drop_type_names(field.typ, mut names, mut seen, first_only)
			}
		}
		SumType {
			if seen[typ.source_type_id()] {
				return
			}
			seen[typ.source_type_id()] = true
			for variant_source_id_3 in tc.sum_types.type_ids(ownership_generic_base_type_name(typ.source_type_id())) or { []u32{} } {
				variant := unalias_type(tc.parse_type(variant_source_id_3))
				// A sum can own its pointer payload. Keep that payload's destructor
				// available even though ordinary borrowed pointers do not own it.
				if variant is Pointer {
					tc.ownership_collect_drop_type_names(variant.base_type, mut names, mut seen, first_only)
				} else {
					tc.ownership_collect_drop_type_names(variant, mut names, mut seen, first_only)
				}
			}
		}
		else {}
	}
}

fn (mut tc TypeChecker) ownership_live_drop_entries() []OwnershipDropEntry {
	st := tc.ownership_state()
	mut candidates := []OwnershipDropCandidate{}
	for name, pos in st.owned_vars {
		if !name.contains('.') && !name.contains('[') {
			candidates << OwnershipDropCandidate{
				name: name
				pos:  int(pos)
			}
		}
	}
	candidates.sort(a.pos > b.pos)
	mut entries := []OwnershipDropEntry{}
	for candidate in candidates {
		if entry := tc.ownership_live_drop_entry(candidate.name) {
			entries << entry
		}
	}
	if tc.autofree_mode && st.moved_assoc_base_owners.len > 0 {
		for name, move in st.moved_vars {
			if tc.ownership_decl_frame_index(name) >= 0 {
				tc.ownership_delayed_assoc_drops(name, move, mut entries)
			}
		}
	}
	return entries
}

// ownership_assoc_guard identifies a branch-dependent update and its local base.
pub fn (tc &TypeChecker) ownership_assoc_guard(id flat.NodeId) int {
	if isnil(tc.ownership) { return 0 }
	return tc.ownership.assoc_guards[int(id)]
}

// A later read prevents disposal at the update. On exit release only fields
// replaced by the actual update, leaving inherited storage to its new owner.
fn (mut tc TypeChecker) ownership_delayed_assoc_drops(name string, move MovedVar, mut entries []OwnershipDropEntry) {
	mut st := tc.ownership_state()
	moves := st.moved_assoc_base_owners[ownership_assoc_base_owner_key(st.cur_fn, name)] or { return }
	if name in st.owned_vars || tc.parse_type(move.type_name) !is Struct
		|| tc.ownership_type_has_explicit_drop(move.type_name) {
		return
	}
	mut varies := false
	mut check_alias := tc.ident_is_mutable_lvalue(name)
	for update in moves {
		release := st.assoc_move_reads[int(update.base_id)]
		check_alias = check_alias || release == .local_alias
		if update.name != name || release in [.keep, .immediate] {
			return
		}
		if update.replaced != moves[0].replaced { varies = true }
	}
	// A custom destructor may own a raw pointer that escapes through a field.
	escapes := tc.ownership_target_escaped_paths(OwnershipDropTarget{ local_aggregate: true }, name, flat.NodeId(-1))
	if (check_alias || escapes.len > 0) && !tc.ownership_assoc_local_reads(flat.NodeId(tc.cur_fn_node_id), name, flat.NodeId(-1), moves[0].base_id) {
		return
	}
	decls := st.projection_escapes.decl_ids[name] or { return }
	if decls.len != 1 { return }
	decl := decls[0]
	if varies {
		// Lowering introduces the guard alongside a single local declaration.
		parent := tc.direct_parent_id(flat.NodeId(decl))
		if !tc.valid_node_id(parent) || tc.a.nodes[int(parent)].kind != .decl_assign
			|| tc.a.nodes[int(parent)].children_count != 2 {
			return
		}
	}
	fields := tc.struct_fields_for_type(move.type_name)
	for update in moves {
		mut inherited := []string{}
		for field in fields {
			if field.name !in update.replaced { inherited << '.' + field.name }
		}
		if inherited.len == fields.len { continue }
		if varies {
			st.assoc_guards[decl] = decl + 1
			st.assoc_guards[int(update.base_id)] = decl + 1
		}
		entries << OwnershipDropEntry{
			name:        name
			type_name:   move.type_name
			moved_paths: inherited
			assoc_guard: if varies { decl + 1 } else { 0 }
			assoc_value: int(update.base_id) + 1
		}
		if !varies { break }
	}
}

// A projection assigned to a local alias is still a borrow if all of its
// subsequent uses read a scalar in place. An escaping alias keeps the field.
fn (tc &TypeChecker) ownership_assoc_local_reads(id flat.NodeId, name string, decl flat.NodeId, base flat.NodeId) bool {
	if !tc.valid_node_id(id) || id == decl { return true }
	node := tc.a.nodes[int(id)]
	if node.kind == .ident && node.value == name {
		mut child := id
		mut parent := tc.direct_parent_id(child)
		for tc.valid_node_id(parent) && tc.a.nodes[int(parent)].kind == .selector {
			child = parent
			parent = tc.direct_parent_id(child)
		}
		if !tc.valid_node_id(parent) { return false }
		p := tc.a.nodes[int(parent)]
		// A builtin string clone reads the old field but owns its own buffer, as
		// does the clone of an array whose elements cannot hold an address.
		// User-defined clone methods may keep a reference to the receiver.
		if p.kind == .call && p.children_count == 1 && tc.a.child(&p, 0) == child {
			receiver := tc.ownership_clone_receiver_id(parent)
			if !tc.valid_node_id(receiver) { return false }
			typ := tc.expr_type(receiver) or { return false }
			return typ is String
				|| (typ is Array && ownership_scalar_cannot_retain_storage(typ.elem_type))
		}
		if p.kind == .prefix && p.op == .mul {
			// As in the projection scan, arithmetic and comparison operands
			// are read in place. An array append can store its right operand.
			use := tc.direct_parent_id(parent)
			if !tc.valid_node_id(use) { return false }
			consumer := tc.a.nodes[int(use)]
			if consumer.kind == .infix { return consumer.op != .left_shift }
			return consumer.kind == .return_stmt
				&& returned_value_is_scalar_copy(tc.expr_type(parent) or { return false })
		}
		// A direct field assignment before the update can only affect the
		// value that the update will consume. Later writes invalidate this proof.
		if tc.valid_node_id(base) && child != id && p.kind in [.assign, .selector_assign]
			&& p.children_count == 2 && tc.a.child(&p, 0) == child {
			stmt := tc.direct_parent_id(tc.direct_parent_id(base))
			return tc.valid_node_id(stmt) && tc.direct_parent_id(stmt) == tc.direct_parent_id(parent)
				&& p.pos.is_valid() && p.pos.offset < tc.a.nodes[int(base)].pos.offset
		}
		if tc.valid_node_id(base) && p.kind == .assoc && tc.a.child(&p, 0) == id { return true }
		if tc.valid_node_id(base) && p.kind == .decl_assign && p.children_count == 2 {
			lhs := tc.a.child(&p, 0)
			if lhs == id { return true }
			alias := tc.a.nodes[int(lhs)]
			if alias.kind == .ident && alias.value != name {
				return tc.ownership_assoc_local_reads(flat.NodeId(tc.cur_fn_node_id), alias.value, lhs, flat.NodeId(-1))
			}
		}
		return false
	}
	if node.kind in [.fn_literal, .lambda_expr] { return false }
	for i in 0 .. node.children_count {
		if !tc.ownership_assoc_local_reads(tc.a.child(&node, i), name, decl, base) { return false }
	}
	return true
}

// ownership_drop_methods_for_type lists the concrete receiver types whose
// destructors are needed when an explicit drop is lowered.
pub fn (tc &TypeChecker) ownership_drop_methods_for_type(typ Type) []u32 {
	if tc.ownership == unsafe { nil } {
		return []u32{}
	}
	mut names := []u32{}
	tc.ownership_collect_drop_type_names(typ, mut names, mut map[u32]bool{}, false)
	return names
}

// ownership_note_discarded_expr_drop_types keeps the destructor of a call result
// that autofree lowering releases immediately when its value is discarded.
fn (mut tc TypeChecker) ownership_note_discarded_expr_drop_types(expr_id flat.NodeId) {
	call_id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(call_id) || tc.a.nodes[int(call_id)].kind != .call {
		return
	}
	call_type := tc.resolve_type(call_id)
	if tc.ownership_type_requires_destruction(call_type) {
		tc.ownership_note_drop_types(tc.ownership_state().cur_fn, [
			OwnershipDropEntry{
				type_name: call_type.source_type_id()
			},
		])
	}
}

// ownership_note_initializer_drop_types keeps the destructors of the values that a struct, array
// or map initializer creates. Lowering also drops values that no scope exit owns, such as a map
// literal entry that a later one overwrites, or a replaced element of a container that is moved
// away. It runs after the reachable code is collected, which is too late for the generic
// functions that such a destructor calls.
fn (mut tc TypeChecker) ownership_note_initializer_drop_types(id flat.NodeId) {
	// Library bodies with value semantics never drop their values.
	if tc.ownership == unsafe { nil } || tc.ownership.library_body_depth > 0 {
		return
	}
	typ := tc.resolve_type(id)
	if tc.ownership_type_requires_drop(typ) {
		tc.ownership_note_drop_types(tc.ownership.cur_fn, [
			OwnershipDropEntry{
				type_name: typ.source_type_id()
			},
		])
	}
}

fn (mut tc TypeChecker) ownership_note_drop_types(_ string, entries []OwnershipDropEntry) {
	mut st := tc.ownership_state()
	for entry in entries {
		mut names := []u32{}
		mut seen := map[u32]bool{}
		tc.ownership_collect_drop_type_names(tc.parse_type(entry.type_name), mut names, mut seen, false)
		for name in names {
			st.drop_type_names[name] = true
		}
	}
}

fn (mut tc TypeChecker) ownership_note_decl(name string) {
	if name == '' || name == '_' {
		return
	}
	borrows := tc.ownership_borrower_snapshot(name)
	mut st := tc.ownership_state()
	// A new local with the name of an earlier -autofree guard binding is not that binding.
	st.autofree_guard_sources.delete('${st.cur_fn}\x01${name}')
	st.closure_captures.delete('${st.cur_fn}\x01${name}')
	st.autofree_unsafe_aliases.delete('${st.cur_fn}\x01${name}')
	st.autofree_static_locals.delete('${st.cur_fn}\x01${name}')
	if st.scope_frames.len == 0 {
		return
	}
	scope_idx := st.scope_frames.len - 1
	if name in st.scope_frames[scope_idx].names {
		return
	}
	children := tc.ownership_child_snapshots(name)
	st.own_scope_frame_names(scope_idx)
	st.scope_frames[scope_idx].names[name] = OwnershipNameSnapshot{
		had_owned:         name in st.owned_vars
		owned_pos:         st.owned_vars[name] or { flat.NodeId(-1) }
		had_type:          st.owned_var_types.contains(name)
		type_name:         st.owned_var_types.type_id(name) or { u32(0) }
		had_moved:         name in st.moved_vars
		moved:             st.moved_vars[name] or { MovedVar{} }
		borrows:           borrows
		children:          children
		had_fn:            name in st.ownership_fn_value_vars
		fn_name:           st.ownership_fn_value_vars[name] or { '' }
		had_pointer_alias: name in st.pointer_index_aliases
		pointer_alias:     st.pointer_index_aliases[name] or { '' }
	}
	st.scope_frames[scope_idx].decl_order << name
}

fn (mut tc TypeChecker) ownership_refresh_scope_snapshot(name string) {
	if name == '' || name == '_' {
		return
	}
	mut st := tc.ownership_state()
	if st.scope_frames.len == 0 {
		return
	}
	scope_idx := st.scope_frames.len - 1
	snap := st.scope_frames[scope_idx].names[name] or { return }
	st.own_scope_frame_names(scope_idx)
	st.scope_frames[scope_idx].names[name] = OwnershipNameSnapshot{
		had_owned:         name in st.owned_vars
		owned_pos:         st.owned_vars[name] or { flat.NodeId(-1) }
		had_type:          st.owned_var_types.contains(name)
		type_name:         st.owned_var_types.type_id(name) or { u32(0) }
		had_moved:         name in st.moved_vars
		moved:             st.moved_vars[name] or { MovedVar{} }
		borrows:           snap.borrows
		children:          tc.ownership_child_snapshots(name)
		had_fn:            name in st.ownership_fn_value_vars
		fn_name:           st.ownership_fn_value_vars[name] or { '' }
		had_pointer_alias: name in st.pointer_index_aliases
		pointer_alias:     st.pointer_index_aliases[name] or { '' }
	}
}

fn (mut tc TypeChecker) ownership_child_snapshots(name string) []OwnershipKeySnapshot {
	if name == '' {
		return []OwnershipKeySnapshot{}
	}
	st := tc.ownership_state()
	mut out := []OwnershipKeySnapshot{}
	for key in tc.ownership_child_state_keys(name) {
		out << OwnershipKeySnapshot{
			name:      key
			had_owned: key in st.owned_vars
			owned_pos: st.owned_vars[key] or { flat.NodeId(-1) }
			had_type:  st.owned_var_types.contains(key)
			type_name: st.owned_var_types.type_id(key) or { u32(0) }
			had_moved: key in st.moved_vars
			moved:     st.moved_vars[key] or { MovedVar{} }
		}
	}
	return out
}

fn (mut tc TypeChecker) ownership_child_state_keys(name string) []string {
	if name == '' {
		return []string{}
	}
	st := tc.ownership_state()
	mut seen := map[string]bool{}
	for key, _ in st.owned_vars {
		if ownership_storage_key_is_descendant(key, name) {
			seen[key] = true
		}
	}
	for key, _ in st.owned_var_types.ids {
		if ownership_storage_key_is_descendant(key, name) {
			seen[key] = true
		}
	}
	for key, _ in st.moved_vars {
		if ownership_storage_key_is_descendant(key, name) {
			seen[key] = true
		}
	}
	mut keys := seen.keys()
	keys.sort()
	return keys
}

fn (mut tc TypeChecker) ownership_clear_descendant_state(name string) {
	mut st := tc.ownership_state()
	for key in tc.ownership_child_state_keys(name) {
		st.owned_vars.delete(key)
		st.owned_var_types.delete(key)
		st.moved_vars.delete(key)
	}
}

fn (mut tc TypeChecker) ownership_note_binding(name string, typ Type, pos flat.NodeId) {
	if tc.ownership_effects_disabled() {
		return
	}
	if name == '' || name == '_' {
		return
	}
	tc.ownership_note_decl(name)
	tc.ownership_release_borrower(name)
	mut st := tc.ownership_state()
	st.moved_vars.delete(name)
	st.autofree_guard_sources.delete('${st.cur_fn}\x01${name}')
	source_id := tc.ownership_guard_source_for_binding(pos, name)
	source_name := tc.ownership_expr_ident_name(source_id)
	// A guard binding `val := t[k]` copies the slot's value while sharing its heap storage, so
	// note the alias; a later `&val` re-stored to `t[k]` then resolves back to that slot.
	if source_name.contains('[') {
		st.pointer_index_aliases[name] = source_name
	} else {
		st.pointer_index_aliases.delete(name)
	}
	// Autofree keeps V1's aliasing semantics (see ownership_report_moved): a guard
	// that reads a variable, field or element borrows its payload. The source keeps
	// its value and stays the owner that frees it, so the binding isn't dropped.
	if tc.autofree_mode && source_name.len > 0 {
		st.owned_vars.delete(name)
		st.owned_var_types.delete(name)
		st.autofree_guard_sources['${st.cur_fn}\x01${name}'] = source_name
		return
	}
	// A mutable guard over a field reached through a pointer aliases that field:
	// the pointee keeps owning the payload, so the binding is a borrow rather than
	// a second owner that would drop the same heap box.
	if source_name.len > 0 && tc.ownership_type_requires_destruction(typ)
		&& tc.ownership_projection_reads_through_pointer(source_id) {
		guard_id := tc.direct_parent_id(source_id)
		if tc.valid_node_id(guard_id) {
			guard := tc.a.node(guard_id)
			if guard.kind == .decl_assign && guard.children_count > 0
				&& tc.a.child_node(guard, 0).is_mut {
				st.owned_vars.delete(name)
				st.owned_var_types.delete(name)
				tc.ownership_add_borrow(source_name, name, pos, true)
				return
			}
		}
	}
	// Check copies of global optional fields like caller-owned fields.
	global_field := source_name.contains('.') && !source_name.contains('[')
		&& tc.ident_is_global_binding(source_name.all_before('.'))
		&& tc.a.node(tc.ownership_unwrap_expr(source_id)).kind == .selector
	// An optional field reached through a pointer or `mut` parameter belongs to its
	// caller. Copy the wrapper's payload as for an ordinary borrowed field read, rather
	// than moving it out and clearing the caller's option. A map lookup guard through a
	// borrowed alias (`if val := t[k]`) is not an option wrapper; it keeps the move check.
	if source_name.len > 0 && (global_field || tc.ownership_projection_reads_through_pointer(source_id))
		&& tc.ownership_type_requires_destruction(typ)
		&& !tc.ownership_guard_source_is_map_lookup(source_id) {
		action := tc.ownership_projection_action(source_id, pos, global_field)
		if action == .clone_value {
			tc.ownership_mark_owned(name, typ, pos)
			return
		}
		if action == .reject_copy {
			return
		}
	}
	// A mut optional parameter is a view of the caller's payload. A mutable
	// guard aliases that storage, while a value guard needs an independent copy.
	if source_name.len > 0 && tc.visible_mut_param_binding_owns_name(source_name)
		&& tc.ownership_type_requires_destruction(typ) {
		view_id := tc.ownership_unwrap_expr(source_id)
		if tc.a.node(view_id).kind == .ident && tc.resolve_type(view_id) is OptionType
			&& unalias_type(typ) !is Pointer {
			guard := tc.a.node(tc.direct_parent_id(source_id))
			if tc.a.child_node(guard, 0).is_mut {
				st.owned_vars.delete(name)
				st.owned_var_types.delete(name)
				tc.ownership_add_borrow(source_name, name, pos, true)
			} else if tc.ownership_projection_action(source_id, pos, true) == .clone_value {
				tc.ownership_mark_owned(name, typ, pos)
			}
			return
		}
	}
	source_participates := source_name.len > 0 && tc.ownership_storage_participates(source_name)
	// A `mut` root owns the slot it indexes only when the root is not itself a borrow. Reading
	// through a borrowed alias (`mut t := &table; if val := t[k]`) leaves the slot owned by the
	// borrowed storage, so the binding is a view, as it already is for an immutable alias.
	mut reads_borrowed_alias := false
	if source_name.len > 0 && !source_participates {
		if _ := tc.ownership_borrowed_alias_source(source_name, false) {
			reads_borrowed_alias = true
		}
	}
	mutable_owned_source := source_name.len > 0 && !reads_borrowed_alias
		&& tc.expr_root_is_mutable_lvalue(source_id) && tc.ownership_type_requires_destruction(typ)
	if tc.ownership_type_is_owned(typ) || source_participates || mutable_owned_source {
		mut moved_source := false
		if source_name.len > 0 {
			tc.ownership_reject_global_move(source_name, pos, name, false)
			if source_name in st.owned_vars {
				moved_source = tc.ownership_move_var_result(source_name, name, pos, false, '', true)
			} else {
				moved_source = tc.ownership_move_overlapping_dynamic_storage(source_name, name, pos, false, '', true).len > 0
			}
		}
		if !source_participates && mutable_owned_source {
			moved_source = true
		}
		if moved_source && tc.valid_node_id(source_id) {
			st.guard_move_reads[int(source_id)] = true
		}
		tc.ownership_mark_owned(name, typ, pos)
		return
	}
	st.owned_vars.delete(name)
	st.owned_var_types.delete(name)
}

// ownership_guard_source_is_map_lookup reports whether the guard source `id` is a map
// lookup (`t[k]`), which yields the stored value itself rather than an option wrapper.
fn (tc &TypeChecker) ownership_guard_source_is_map_lookup(id flat.NodeId) bool {
	source_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(source_id) {
		return false
	}
	node := tc.a.nodes[int(source_id)]
	if node.kind != .index || node.children_count == 0 {
		return false
	}
	return unalias_type(unwrap_pointer(tc.resolve_type(tc.a.child(&node, 0)))) is Map
}

// if_guard_opens_scope reports whether the transformer lowers the guard `cond_id` into a
// block with its own cleanup scope (see make_block_prefix_scope_drops). A channel receive
// guard is lowered into a plain block.
fn (tc &TypeChecker) if_guard_opens_scope(cond_id flat.NodeId) bool {
	if !tc.valid_node_id(cond_id) {
		return false
	}
	cond := tc.a.node(cond_id)
	if cond.kind != .decl_assign || cond.children_count < 2 {
		return false
	}
	mut rhs := tc.a.child_node(cond, 1)
	for rhs.kind == .paren && rhs.children_count > 0 {
		rhs = tc.a.child_node(rhs, 0)
	}
	return rhs.kind != .prefix || rhs.op != .arrow
}

// OwnershipGuardCallSlots holds per-slot bit sets for a guard over a multi-value call.
// `drops` are owned slots bound to `_`, which the transformer drops when the guard
// succeeds. `clones` are named slots that may share storage with a dropped slot, as in
// `return e, e.cat`, so the transformer binds them to copies.
struct OwnershipGuardCallSlots {
	drops  u64
	clones u64
}

// ownership_note_guard_call_slots gives the bindings of an -autofree guard over a call
// that returns several values the ownership of `a, b := f() or { ... }`. Only the guard's
// temporary holds the payload otherwise, and it is never freed.
fn (mut tc TypeChecker) ownership_note_guard_call_slots(cond_id flat.NodeId) {
	if !tc.autofree_mode || tc.ownership_effects_disabled() || !tc.valid_node_id(cond_id) {
		return
	}
	node := tc.a.nodes[int(cond_id)]
	if node.kind != .decl_assign || node.children_count < 2 {
		return
	}
	rhs_id := tc.a.child(&node, 1)
	call_id := tc.ownership_unwrap_expr(rhs_id)
	if !tc.valid_node_id(call_id) || tc.a.nodes[int(call_id)].kind != .call {
		return
	}
	rhs_type := unalias_type(tc.resolve_type(rhs_id))
	payload := if rhs_type is OptionType {
		unalias_type(rhs_type.base_type)
	} else if rhs_type is ResultType {
		unalias_type(rhs_type.base_type)
	} else {
		return
	}
	if payload !is MultiReturn {
		return
	}
	multi := payload as MultiReturn
	lhs_ids := tc.if_guard_lhs_ids(node)
	tc.ownership_after_multi_return_decl_assign(lhs_ids, rhs_id, multi, cond_id)
	owned_slots := tc.ownership_state().ownership_fn_return_slots[tc.ownership_call_name(rhs_id)] or {
		[]int{}
	}
	mut slots := OwnershipGuardCallSlots{}
	mut shared_slots := []int{}
	for i, lhs_id in lhs_ids {
		if i >= 64 || i >= multi.types.len || !tc.ownership_type_requires_destruction(multi.types[i]) {
			continue
		}
		name := tc.a.nodes[int(lhs_id)].value
		if i in owned_slots || tc.ownership_type_is_owned(multi.types[i]) {
			if name == '_' {
				slots = OwnershipGuardCallSlots{
					...slots
					drops: slots.drops | (u64(1) << i)
				}
			}
			continue
		}
		if name == '_' {
			continue
		}
		// A slot that the callee does not own can be a view of another slot.
		if _ := tc.ownership_borrowed_copy_missing_clone(rhs_id, multi.types[i]) {
			// Without a copy, the dropped slots could free its storage.
			return
		}
		slots = OwnershipGuardCallSlots{
			...slots
			clones: slots.clones | (u64(1) << i)
		}
		shared_slots << i
	}
	if slots.drops == 0 {
		return
	}
	for i in shared_slots {
		name := tc.a.nodes[int(lhs_ids[i])].value
		tc.ownership_release_borrower(name)
		tc.ownership_clear_descendant_state(name)
		tc.ownership_mark_owned(name, multi.types[i], cond_id)
	}
	tc.ownership_state().guard_call_slots[int(cond_id)] = slots
}

// ownership_autofree_guard_source returns the owned source that the -autofree guard binding
// `name` borrows (see ownership_note_binding). Moving the binding out, such as returning it,
// moves its source, so the source doesn't free the payload that the binding passed on.
fn (mut tc TypeChecker) ownership_autofree_guard_source(name string) ?string {
	if !tc.autofree_mode || name == '' {
		return none
	}
	st := tc.ownership_state()
	if name in st.owned_vars {
		return none
	}
	source := st.autofree_guard_sources['${st.cur_fn}\x01${name}'] or { return none }
	if source !in st.owned_vars {
		return none
	}
	return source
}

// ownership_return_clones_sum_cast_of_borrowing_guard is
// ownership_return_clones_borrowing_guard for the value of a sum type cast
// (`return Sum(name)`). The sum type holds a copy of the value, so the value is
// cloned the same as when it is returned without the cast.
fn (mut tc TypeChecker) ownership_return_clones_sum_cast_of_borrowing_guard(expr_id flat.NodeId) bool {
	id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind != .cast_expr || node.children_count != 1
		|| unalias_type(tc.resolve_type(id)) !is SumType {
		return false
	}
	value_id := tc.ownership_unwrap_expr(tc.a.child(&node, 0))
	if !tc.valid_node_id(value_id) || tc.a.nodes[int(value_id)].kind != .ident {
		return false
	}
	name := tc.a.nodes[int(value_id)].value
	if !tc.autofree_mode || name == '' {
		return false
	}
	mut st := tc.ownership_state()
	if name in st.owned_vars {
		return false
	}
	source := st.autofree_guard_sources['${st.cur_fn}\x01${name}'] or { return false }
	if source in st.owned_vars {
		return false
	}
	// Unlike a value returned as it is, the value is a copy even when it has a sum
	// type with a pointer variant: the cast stores it in new storage.
	typ := tc.resolve_type(value_id)
	if !tc.ownership_type_requires_destruction(typ) {
		return false
	}
	if _ := tc.ownership_borrowed_copy_missing_clone(value_id, typ) {
		return false
	}
	st.borrowed_projection_actions[int(value_id)] = .clone_value
	// The cast holds that clone, so it is a new value that the return does not clone
	// again (see ownership_expr_borrows_storage).
	st.borrowed_projection_actions[int(id)] = .owned_value
	if expr_id != id {
		st.borrowed_projection_actions[int(expr_id)] = .owned_value
	}
	return true
}

// ownership_return_clones_borrowing_guard marks `return name` as a copy when `name` is an
// -autofree guard binding (see ownership_note_binding) of storage that the function
// doesn't own, such as a field of a parameter. The binding borrows that storage, and the
// caller frees the result.
fn (mut tc TypeChecker) ownership_return_clones_borrowing_guard(name string, expr_id flat.NodeId) bool {
	if !tc.autofree_mode || name == '' {
		return false
	}
	mut st := tc.ownership_state()
	if name in st.owned_vars {
		return false
	}
	source := st.autofree_guard_sources['${st.cur_fn}\x01${name}'] or { return false }
	if source in st.owned_vars {
		return false
	}
	id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(id) || tc.a.nodes[int(id)].kind != .ident {
		return false
	}
	typ := tc.resolve_type(id)
	if !tc.ownership_type_requires_destruction(typ) {
		return false
	}
	mut seen := map[u32]bool{}
	if tc.ownership_owned_storage_contains_pointer_sum(typ, 0, mut seen) {
		return false
	}
	if _ := tc.ownership_borrowed_copy_missing_clone(id, typ) {
		return false
	}
	st.borrowed_projection_actions[int(expr_id)] = .clone_value
	st.borrowed_projection_actions[int(id)] = .clone_value
	return true
}

// ownership_return_clones_closure_capture marks `return name` as a copy when `name` is,
// or projects from, a value that an -autofree closure captured. The closure context keeps
// owning its captures across calls, and the caller frees the result.
fn (mut tc TypeChecker) ownership_return_clones_closure_capture(name string, expr_id flat.NodeId) bool {
	if !tc.autofree_mode || name == '' {
		return false
	}
	mut st := tc.ownership_state()
	root := name.all_before('.').all_before('[')
	if '${st.cur_fn}\x01${root}' !in st.closure_captures || root in st.owned_vars
		|| name in st.owned_vars {
		return false
	}
	id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(id) || tc.a.nodes[int(id)].kind !in [.ident, .selector, .index] {
		return false
	}
	typ := tc.resolve_type(id)
	if !tc.ownership_type_requires_destruction(typ) {
		return false
	}
	mut seen := map[u32]bool{}
	if tc.ownership_owned_storage_contains_pointer_sum(typ, 0, mut seen) {
		return false
	}
	if _ := tc.ownership_borrowed_copy_missing_clone(id, typ) {
		return false
	}
	st.borrowed_projection_actions[int(expr_id)] = .clone_value
	st.borrowed_projection_actions[int(id)] = .clone_value
	return true
}

// ownership_name_is_closure_capture reports whether `name`, or the root it
// projects from, is captured by the fn literal being checked. The closure
// context keeps owning a capture across invocations, so a read through it must
// not consume the storage.
fn (tc &TypeChecker) ownership_name_is_closure_capture(name string) bool {
	if name == '' || tc.ownership == unsafe { nil } {
		return false
	}
	root_end := name.index_any('.[')
	root := if root_end > 0 { name[..root_end] } else { name }
	st := tc.ownership
	return st.closure_captures['${st.cur_fn}\x01${root}']
}

fn (mut tc TypeChecker) ownership_guard_source_for_binding(cond_id flat.NodeId, name string) flat.NodeId {
	if !tc.valid_node_id(cond_id) || name == '' {
		return flat.empty_node
	}
	node := tc.a.nodes[int(cond_id)]
	if node.kind == .decl_assign && node.children_count >= 2 {
		lhs_id := tc.a.child(&node, 0)
		lhs := tc.a.nodes[int(lhs_id)]
		if lhs.kind == .ident && lhs.value == name {
			return tc.a.child(&node, 1)
		}
		return flat.empty_node
	}
	if node.kind == .infix && node.op == .logical_and && node.children_count >= 2 {
		left_source := tc.ownership_guard_source_for_binding(tc.a.child(&node, 0), name)
		if tc.valid_node_id(left_source) {
			return left_source
		}
		return tc.ownership_guard_source_for_binding(tc.a.child(&node, 1), name)
	}
	return flat.empty_node
}

fn (mut tc TypeChecker) ownership_after_collect() {
	mut st := tc.ownership_state()
	st.drop_requirements = map[string]map[u64]bool{}
	if tc.autofree_mode {
		for method_name, _ in tc.fn_ret_types {
			if !method_name.ends_with('.free') {
				continue
			}
			// A receiver that was never interned names no collected struct.
			receiver_id := flat.source_type_existing_id(method_name.all_before_last('.')) or {
				continue
			}
			if receiver_id in tc.structs {
				st.own_summaries()
				st.drop_structs[receiver_id] = true
				st.owned_structs[receiver_id] = true
			}
		}
	}
	for qname_id, impls_id in tc.struct_implements.ids {
		for iface_id in impls_id {
			short := flat.source_type_syntax(iface_id).unqualified()
			match short {
				ownership_source_owned {
					st.own_summaries()
					st.owned_structs[qname_id] = true
				}
				ownership_source_copy {
					st.own_summaries()
					st.copy_structs[qname_id] = true
				}
				ownership_source_drop {
					st.own_summaries()
					st.drop_structs[qname_id] = true
					st.owned_structs[qname_id] = true
				}
				else {}
			}
		}
	}
	mut cur_module := ''
	for i in tc.top_level_idx {
		node := tc.a.nodes[i]
		match node.kind {
			.module_decl {
				cur_module = node.value
			}
			.global_decl {
				tc.ownership_collect_global_decl(tc.ownership_node_module(node, cur_module), node)
			}
			.fn_decl {
				tc.ownership_collect_fn_signature(node)
				tc.ownership_collect_fn_param_mut(cur_module, node)
			}
			.c_fn_decl {
				tc.ownership_collect_c_fn_param_mut(node)
			}
			else {}
		}
	}
	if tc.autofree_mode {
		// These APIs return independent allocations through raw pointer/alias
		// construction, which cannot be inferred from their return expressions.
		// str() clears the builder's length but keeps its reusable backing buffer.
		for name in ['strings.new_builder', 'strings.Builder.str'] {
			if name in tc.fn_ret_types && tc.ownership_fn_declared_in_stdlib_module(name, 'strings') {
				st.mark_fn_return_owned(name)
				st.ownership_fn_return_slots[name] = [0]
			}
		}
	}
	fn_items := tc.ownership_fn_scan_items()
	max_rounds := ownership_prescan_max_rounds(fn_items.len)
	saved_resolve_memo := tc.body_resolve_memo
	tc.body_resolve_memo = &BodyResolveMemo{}
	// The prescans resolve every body before the check forks, which bring their
	// own memos. Give the collecting checker the same private name and import
	// memos for their duration; both revalidate against the file, module and
	// table sizes on every lookup.
	saved_qualify_cache := tc.qualify_name_cache
	saved_import_cache := tc.import_info_cache
	if check_memos_enabled() {
		if isnil(saved_qualify_cache) {
			tc.qualify_name_cache = &QualifyNameCache{}
		}
		if isnil(saved_import_cache) {
			tc.import_info_cache = &ImportInfoCache{}
		}
	}
	tc.ownership_prescan_fn_returns(fn_items, max_rounds)
	tc.ownership_prescan_owned_call_params(fn_items, max_rounds)
	tc.qualify_name_cache = saved_qualify_cache
	tc.import_info_cache = saved_import_cache
	tc.body_resolve_memo = saved_resolve_memo
	tc.ownership_collect_globals_after_prescan()
}

fn (mut tc TypeChecker) ownership_collect_globals_after_prescan() {
	mut cur_module := ''
	for i in tc.top_level_idx {
		node := tc.a.nodes[i]
		match node.kind {
			.module_decl {
				cur_module = node.value
			}
			.global_decl {
				tc.ownership_collect_global_decl(tc.ownership_node_module(node, cur_module), node)
			}
			else {}
		}
	}
}

fn (tc &TypeChecker) ownership_node_module(node flat.Node, fallback string) string {
	if source_file := tc.a.source_files[node.pos.id] {
		return tc.file_modules[source_file.name] or { fallback }
	}
	return fallback
}

fn (mut tc TypeChecker) ownership_collect_global_decl(cur_module string, node flat.Node) {
	saved_file := tc.cur_file
	saved_module := tc.cur_module
	if source_file := tc.a.source_files[node.pos.id] {
		tc.cur_file = source_file.name
	}
	tc.cur_module = cur_module
	mut st := tc.ownership_state()
	for i in 0 .. node.children_count {
		field := tc.a.child_node(&node, i)
		mut typ := *tc.parse_type(field.typ)
		mut init_owned := false
		if field.children_count > 0 {
			init_id := tc.a.child(field, 0)
			if typ is Void {
				typ = tc.resolve_type(init_id)
			}
			init_owned = tc.ownership_expr_is_to_owned_call(init_id)
				|| tc.ownership_expr_is_owned_clone_call(init_id)
				|| tc.ownership_expr_is_owned_filter_call(init_id)
				|| tc.ownership_expr_is_ownership_call_in_module(init_id, cur_module)
		}
		if field.value.len > 0 {
			qname := ownership_qualify_name(cur_module, field.value)
			if tc.ownership_type_is_owned(typ) || init_owned {
				type_name_id := typ.source_type_id()
				st.own_summaries()
				st.owned_globals.set_id(qname, type_name_id)
				if qname == field.value {
					st.owned_globals.set_id(field.value, type_name_id)
				}
			}
			if field.children_count > 0 {
				tc.ownership_collect_global_init_descendants(field.value, qname, tc.a.child(field, 0))
			}
		}
	}
	tc.cur_file = saved_file
	tc.cur_module = saved_module
}

fn (mut tc TypeChecker) ownership_collect_global_init_descendants(name string, qname string, expr_id flat.NodeId) bool {
	return tc.ownership_collect_global_init_descendant(name, qname, '', expr_id)
}

fn (mut tc TypeChecker) ownership_collect_global_init_descendant(name string, qname string, suffix string, expr_id flat.NodeId) bool {
	if name == '' || !tc.valid_node_id(expr_id) {
		return false
	}
	id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.array_literal {
			mut marked := false
			for i in 0 .. node.children_count {
				if tc.ownership_collect_global_init_descendant(name, qname, '${suffix}[${i}]', tc.a.child(&node, i)) {
					marked = true
				}
			}
			return marked
		}
		.array_init {
			mut marked := false
			mut elem_idx := 0
			for i in 0 .. node.children_count {
				child_id := tc.a.child(&node, i)
				child := tc.a.nodes[int(child_id)]
				if child.kind == .field_init {
					if child.value == 'init' && child.children_count > 0 {
						if tc.ownership_collect_global_init_descendant(name, qname, '${suffix}[*]', tc.a.child(&child, 0)) {
							marked = true
						}
					}
					continue
				}
				if tc.ownership_collect_global_init_descendant(name, qname, '${suffix}[${elem_idx}]', child_id) {
					marked = true
				}
				elem_idx++
			}
			return marked
		}
		.map_init {
			mut marked := false
			for i := 0; i < node.children_count; i += 2 {
				key_id := tc.a.child(&node, i)
				if tc.ownership_collect_global_init_descendant(name, qname, ownership_map_key_storage_suffix(suffix), key_id) {
					marked = true
				}
				if i + 1 >= node.children_count {
					break
				}
				key_part := tc.ownership_index_key_part(key_id)
				if key_part.len == 0 {
					continue
				}
				if tc.ownership_collect_global_init_descendant(name, qname, '${suffix}[${key_part}]', tc.a.child(&node, i + 1)) {
					marked = true
				}
			}
			return marked
		}
		.struct_init {
			init_type := tc.parse_type(node.source_value_id())
			return tc.ownership_collect_global_struct_init_descendants(name, qname, suffix, node, init_type, map[string]bool{})
		}
		.assoc {
			return tc.ownership_collect_global_assoc_init_descendants(name, qname, suffix, id, map[string]bool{})
		}
		else {}
	}

	marked_call_descendants := tc.ownership_collect_global_call_return_descendants(name, qname, suffix, id)
	if !tc.ownership_global_init_expr_is_owned(id, ownership_global_module_name(name, qname)) {
		return marked_call_descendants
	}
	tc.ownership_mark_owned_global(name, qname, suffix, tc.resolve_type(id).source_type_id())
	return true
}

fn (mut tc TypeChecker) ownership_mark_owned_global(name string, qname string, suffix string, type_name_id u32) {
	mut st := tc.ownership_state()
	st.own_summaries()
	st.owned_globals.set_id(qname + suffix, type_name_id)
	if qname == name {
		st.owned_globals.set_id(name + suffix, type_name_id)
	}
}

fn (mut tc TypeChecker) ownership_collect_global_struct_init_descendants(name string, qname string, suffix string, node flat.Node, init_type Type, skip_fields map[string]bool) bool {
	fields := if init_type is Struct {
		tc.structs[init_type.source_type_id()] or { []StructField{} }
	} else {
		[]StructField{}
	}
	mut marked := false
	mut explicit_fields := map[string]bool{}
	for i in 0 .. node.children_count {
		field := tc.a.child_node(&node, i)
		if field.kind != .field_init || field.children_count == 0 {
			continue
		}
		mut field_name := field.value
		if field_name.len == 0 && i < fields.len {
			field_name = fields[i].name
		}
		if field_name.len == 0 || field_name in skip_fields {
			continue
		}
		explicit_fields[field_name] = true
		if tc.ownership_collect_global_init_descendant(name, qname, '${suffix}.${field_name}', tc.a.child(field, 0)) {
			marked = true
		}
	}
	if init_type is Struct {
		if decl := tc.ownership_struct_decl_node(init_type.source_type_id()) {
			for i in 0 .. decl.children_count {
				field := tc.a.child_node(decl, i)
				if field.kind != .field_decl || field.children_count == 0 || field.value.len == 0
					|| field.value in explicit_fields || field.value in skip_fields {
					continue
				}
				if tc.ownership_collect_global_init_descendant(name, qname, '${suffix}.${field.value}', tc.a.child(field, 0)) {
					marked = true
				}
			}
		}
	}
	return marked
}

fn (mut tc TypeChecker) ownership_collect_global_assoc_init_descendants(name string, qname string, suffix string, id flat.NodeId, skip_fields map[string]bool) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind != .assoc || node.children_count == 0 {
		return false
	}
	init_type := tc.resolve_type(id)
	if init_type !is Struct {
		return false
	}
	fields := tc.structs[(init_type as Struct).source_type_id()] or { []StructField{} }
	mut explicit_fields := map[string]bool{}
	for i in 1 .. node.children_count {
		field := tc.a.child_node(&node, i)
		if field.kind != .field_init || field.children_count == 0 {
			continue
		}
		mut field_name := field.value
		field_idx := i - 1
		if field_name.len == 0 && field_idx < fields.len {
			field_name = fields[field_idx].name
		}
		if field_name.len > 0 {
			explicit_fields[field_name] = true
		}
	}
	mut base_skip_fields := skip_fields.clone()
	for field_name, _ in explicit_fields {
		base_skip_fields[field_name] = true
	}
	mut marked := false
	base_id := tc.a.child(&node, 0)
	if tc.ownership_collect_global_assoc_base_descendants(name, qname, suffix, base_id, base_skip_fields) {
		marked = true
	}
	for i in 1 .. node.children_count {
		field := tc.a.child_node(&node, i)
		if field.kind != .field_init || field.children_count == 0 {
			continue
		}
		mut field_name := field.value
		field_idx := i - 1
		if field_name.len == 0 && field_idx < fields.len {
			field_name = fields[field_idx].name
		}
		if field_name.len == 0 || field_name in skip_fields {
			continue
		}
		if tc.ownership_collect_global_init_descendant(name, qname, '${suffix}.${field_name}', tc.a.child(field, 0)) {
			marked = true
		}
	}
	return marked
}

fn (mut tc TypeChecker) ownership_collect_global_assoc_base_descendants(name string, qname string, suffix string, base_id flat.NodeId, skip_fields map[string]bool) bool {
	base_name := tc.ownership_expr_ident_name(base_id)
	if base_name.len > 0 {
		return tc.ownership_collect_global_assoc_named_base_descendants(name, qname, suffix, base_name, skip_fields)
	}
	id := tc.ownership_unwrap_expr(base_id)
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.struct_init {
			init_type := tc.parse_type(node.source_value_id())
			return tc.ownership_collect_global_struct_init_descendants(name, qname, suffix, node, init_type, skip_fields)
		}
		.assoc {
			return tc.ownership_collect_global_assoc_init_descendants(name, qname, suffix, id, skip_fields)
		}
		else {
			return tc.ownership_collect_global_init_descendant(name, qname, suffix, base_id)
		}
	}
}

fn (mut tc TypeChecker) ownership_collect_global_call_return_descendants(name string, qname string, suffix string, expr_id flat.NodeId) bool {
	call_id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(call_id) {
		return false
	}
	node := tc.a.nodes[int(call_id)]
	if node.kind != .call {
		return false
	}
	fn_name := tc.ownership_call_name_in_module(call_id, ownership_global_module_name(name, qname))
	if fn_name.len == 0 {
		return false
	}
	descs := tc.ownership_state().ownership_fn_return_descs[fn_name] or {
		[]OwnershipReturnDescendant{}
	}
	mut marked := false
	for desc in descs {
		if desc.slot_idx != 0 {
			continue
		}
		tc.ownership_mark_owned_global(name, qname, suffix + desc.suffix, desc.type_name)
		marked = true
	}
	return marked
}

fn (mut tc TypeChecker) ownership_collect_global_assoc_named_base_descendants(name string, qname string, suffix string, base_name string, skip_fields map[string]bool) bool {
	base_key := ownership_global_assoc_base_key(name, qname, base_name)
	mut marked := false
	st := tc.ownership_state()
	for source_name, type_name_id in st.owned_globals.ids {
		type_name_source_id := type_name_id

		if source_name != base_key && !ownership_storage_key_is_descendant(source_name, base_key) {
			continue
		}
		if source_name != base_key
			&& ownership_assoc_base_descendant_overridden(base_key, source_name, skip_fields) {
			continue
		}
		target_suffix := if source_name == base_key {
			suffix
		} else {
			suffix + source_name[base_key.len..]
		}
		tc.ownership_mark_owned_global(name, qname, target_suffix, type_name_source_id)
		marked = true
	}
	return marked
}

fn ownership_global_assoc_base_key(name string, qname string, base_name string) string {
	if base_name == '' || base_name.contains('.') || qname == name {
		return base_name
	}
	module_name := qname.all_before_last('.')
	if module_name.len == 0 || module_name == qname {
		return base_name
	}
	return ownership_qualify_storage_key(module_name, base_name)
}

fn ownership_global_module_name(name string, qname string) string {
	if qname == name || !qname.contains('.') {
		return ''
	}
	return qname.all_before_last('.')
}

fn (mut tc TypeChecker) ownership_global_init_expr_is_owned(id flat.NodeId, module_name string) bool {
	return tc.ownership_expr_is_to_owned_call(id) || tc.ownership_expr_is_owned_clone_call(id)
		|| tc.ownership_expr_is_owned_filter_call(id)
		|| tc.ownership_expr_is_ownership_call_in_module(id, module_name)
		|| tc.ownership_type_is_owned(tc.resolve_type(id))
}

fn ownership_qualify_name(module_name string, name string) string {
	if module_name == '' || module_name == 'main' || module_name == 'builtin'
		|| name.contains('.') {
		return name
	}
	return '${module_name}.${name}'
}

fn ownership_qualify_storage_key(module_name string, name string) string {
	if module_name == '' || module_name == 'main' || module_name == 'builtin' || name == '' {
		return name
	}
	mut root_end := name.len
	if dot_idx := name.index('.') {
		root_end = dot_idx
	}
	if bracket_idx := name.index('[') {
		if bracket_idx < root_end {
			root_end = bracket_idx
		}
	}
	if root_end <= 0 {
		return name
	}
	root := name[..root_end]
	if root == module_name {
		return name
	}
	return '${module_name}.${root}${name[root_end..]}'
}

fn ownership_qualify_fn_decl_name(module_name string, name string) string {
	if module_name == '' || module_name == 'main' || module_name == 'builtin' {
		return name
	}
	if !name.contains('.') || name.starts_with('${module_name}.') {
		return ownership_qualify_name(module_name, name)
	}
	receiver := name.all_before_last('.')
	if receiver.contains('.') {
		return name
	}
	method := name.all_after_last('.')
	return '${module_name}.${receiver}.${method}'
}

fn (tc &TypeChecker) ownership_fn_scan_items() []OwnershipFnScanItem {
	mut items := []OwnershipFnScanItem{}
	mut cur_file := ''
	mut cur_module := ''
	mut previous_decl := -1
	for i in tc.top_level_idx {
		node := tc.a.nodes[i]
		match node.kind {
			.file {
				cur_file = node.value
				cur_module = tc.file_modules[cur_file] or { '' }
			}
			.module_decl {
				cur_module = node.value
			}
			.fn_decl {
				items << OwnershipFnScanItem{
					idx:      i
					range_lo: previous_decl + 1
					file:     cur_file
					module:   cur_module
					name:     ownership_qualify_fn_decl_name(cur_module, node.value)
				}
			}
			else {}
		}
		previous_decl = i
	}
	return items
}

fn ownership_struct_implements(node flat.Node) []u32 {
	mut out := []u32{}
	for part in ownership_struct_typ_parts(node.typ_text()) {
		if part.starts_with('implements=') {
			for iface in part['implements='.len..].split('|') {
				clean := iface.trim_space()
				if clean.len > 0 {
					out << flat.source_type_id(clean)
				}
			}
		}
	}
	return out
}

fn ownership_struct_typ_parts(typ string) []string {
	mut parts := []string{}
	mut start := 0
	mut depth := 0
	for i, ch in typ {
		if ch == `[` {
			depth++
		} else if ch == `]` {
			if depth > 0 {
				depth--
			}
		} else if ch == `,` && depth == 0 {
			parts << typ[start..i]
			start = i + 1
		}
	}
	parts << typ[start..]
	return parts
}

fn (mut tc TypeChecker) ownership_collect_fn_signature(node flat.Node) {
	if !node.value.contains('.') || node.children_count == 0 {
		return
	}
	recv := tc.a.child_node(&node, 0)
	if recv.kind != .param || recv.typ == 0 || flat.source_type_shape(recv.typ).has(.pointer) || recv.op == .amp {
		return
	}
	short_type := flat.source_type_name(flat.source_type_syntax(recv.typ).unqualified())
	method_name := node.value.all_after_last('.')
	mut st := tc.ownership_state()
	st.own_summaries()
	st.value_receiver_methods['${short_type}.${method_name}'] = true
	st.value_receiver_methods['${recv.typ_text()}.${method_name}'] = true
}

fn (mut tc TypeChecker) ownership_collect_fn_param_mut(module_name string, node flat.Node) {
	mut params := tc.ownership_node_param_mut_flags(node)
	params = tc.ownership_param_mut_with_implicit_veb_ctx(node, params)
	name := ownership_qualify_fn_decl_name(module_name, node.value)
	tc.ownership_register_fn_param_mut(name, params)
	if name != node.value && (node.value.contains('.') || module_name in ['', 'main', 'builtin']) {
		tc.ownership_register_fn_param_mut(node.value, params)
	}
}

fn (mut tc TypeChecker) ownership_collect_c_fn_param_mut(node flat.Node) {
	params := tc.ownership_node_param_mut_flags(node)
	tc.ownership_register_fn_param_mut(node.value, params)
	if !node.value.starts_with('C.') {
		tc.ownership_register_fn_param_mut('C.${node.value}', params)
	}
}

fn (tc &TypeChecker) ownership_node_param_mut_flags(node flat.Node) []bool {
	mut params := []bool{}
	for i in 0 .. node.children_count {
		child := tc.a.child_node(&node, i)
		if child.kind == .param {
			params << (child.op == .amp || child.is_mut)
		}
	}
	return params
}

fn (tc &TypeChecker) ownership_param_mut_with_implicit_veb_ctx(node flat.Node, params []bool) []bool {
	if !tc.fn_needs_implicit_veb_ctx(node) {
		return params
	}
	insert_idx := tc.fn_implicit_veb_ctx_insert_index(node)
	mut result := []bool{cap: params.len + 1}
	for i, param in params {
		if i == insert_idx {
			result << false
		}
		result << param
	}
	if insert_idx >= params.len {
		result << false
	}
	return result
}

fn (mut tc TypeChecker) ownership_register_fn_param_mut(name string, params []bool) {
	tc.ownership_register_fn_param_mut_alias(name, params)
	lowered_name := naming.c_name(name)
	if lowered_name != name {
		tc.ownership_register_fn_param_mut_alias(lowered_name, params)
	}
	if name.ends_with('.str') {
		receiver := name.all_before_last('.')
		legacy_name := '${receiver}_str'
		if !legacy_name.contains('.') {
			tc.ownership_register_fn_param_mut_alias(legacy_name, params)
		}
	}
}

fn (mut tc TypeChecker) ownership_register_fn_param_mut_alias(name string, params []bool) {
	tc.ownership_state().ownership_fn_param_mut[name] = params.clone()
}

// ownership_prescan_round_fork returns the checker that runs one prescan round in
// a disposable arena. A round registers fn literals in the item index maps, so the
// fork gets private copies: shared map buffers would receive keys from the round
// arena, or grow into storage that this checker never sees. The fork also starts
// from this checker's diagnostics, so a round reports what the scans reject
// (e.g. a sum pointer to a branch-local) without repeating earlier diagnostics.
fn (mut tc TypeChecker) ownership_prescan_round_fork() &TypeChecker {
	mut r := tc.fork_for_parallel_check()
	r.verbose = tc.verbose
	r.errors = tc.errors.clone()
	r.notices = tc.notices.clone()
	r.ownership_return_item_by_name = tc.ownership_return_item_by_name.clone()
	r.ownership_param_item_by_name = tc.ownership_param_item_by_name.clone()
	return r
}

// ownership_prescan_round_promote copies the item index entries that the round `r`
// added back into this checker. Call it after leaving the round arena: inserting a
// new key clones the key into the current arena. The round's diagnostics replace
// this checker's, which stayed unchanged while the round ran on the fork.
fn (mut tc TypeChecker) ownership_prescan_round_promote(r &TypeChecker) {
	tc.errors = merged_scoped_diagnostics(r.errors, tc.errors, tc.errors.len)
	tc.notices = merged_scoped_diagnostics(r.notices, tc.notices, tc.notices.len)
	ownership_promote_item_indexes(mut tc.ownership_return_item_by_name, r.ownership_return_item_by_name)
	ownership_promote_item_indexes(mut tc.ownership_param_item_by_name, r.ownership_param_item_by_name)
}

fn ownership_promote_item_indexes(mut dst map[string]int, src map[string]int) {
	for name, item_idx in src {
		if existing := dst[name] {
			if existing == item_idx {
				continue
			}
		}
		dst[name] = item_idx
	}
}

fn (mut tc TypeChecker) ownership_prescan_fn_returns(items []OwnershipFnScanItem, max_rounds int) {
	if items.len == 0 {
		return
	}
	scan_sum_storage := tc.ownership_sum_prescan_needed()
	tc.ownership_return_item_by_name = map[string]int{}
	for item_idx, item in items {
		tc.ownership_return_item_by_name[item.name] = item_idx
	}
	tc.ownership_return_edges = []u64{cap: items.len * 8}
	tc.ownership_return_record_calls = true
	mut pending := []bool{len: items.len, init: true}
	mut rounds := 0
	mut not_converged_idx := -1
	for {
		rounds++
		// One round allocates a fresh set of maps for every function. Keep those
		// scratch allocations in a disposable arena, and promote only the inferred
		// results before releasing it; otherwise a round over ~18k functions stays
		// live for the whole compilation in a `-prealloc` compiler. The round can
		// only use its own arena when forks get private interners; otherwise types
		// interned by the round would be freed while tc's interner still holds them.
		mut r := tc
		round_scope := check_worker_scope_begin(tc.scope_parallel_check_workers)
		if round_scope != unsafe { nil } {
			r = tc.ownership_prescan_round_fork()
			// Retain dependencies recorded in earlier rounds: later rounds scan only
			// pending functions, so callers that are not scanned this round must
			// still be queued when one of their callees changes.
			r.ownership_return_edges = tc.ownership_return_edges.clone()
			r.ownership_return_record_calls = true
		}
		mut scanned_items := 0
		mut changed_items := []int{}
		for item_idx := items.len - 1; item_idx >= 0; item_idx-- {
			if !pending[item_idx] {
				continue
			}
			if rounds > max_rounds {
				not_converged_idx = item_idx
				break
			}
			scanned_items++
			r.ownership_return_current_item = item_idx
			r.ownership_return_item_changed = false
			item := items[item_idx]
			r.ownership_state().return_prescan_decl = item.idx
			item_before := r.ownership_return_prescan_fn_state_count(item.name)
			r.cur_file = item.file
			r.cur_module = item.module
			if !isnil(r.body_resolve_memo) {
				r.body_resolve_memo.begin(item.range_lo, item.idx)
			}
			node := r.a.nodes[item.idx]
			if node.typ == 0 || node.typ == flat.source_type_void {
				if scan_sum_storage {
					previous_fn := r.ownership_state().cur_fn
					r.ownership_state().cur_fn = item.name
					r.ownership_prescan_sum_local_returns(item.name, node)
					r.ownership_state().cur_fn = previous_fn
				}
				continue
			}
			r.ownership_prescan_fn_return_node(item.name, node, scan_sum_storage)
			if r.ownership_return_item_changed
				|| r.ownership_return_prescan_fn_state_count(item.name) != item_before {
				changed_items << item_idx
			}
		}
		// Detach before building the next round's state so those allocations
		// go to the parent arena; the scope's storage stays readable until freed.
		check_worker_scope_leave(round_scope)
		mut done := not_converged_idx >= 0
		mut next_pending := pending
		if !done {
			r.timing_profile('  [ttime]   ownership return round ${rounds}: ${scanned_items} scanned, ${changed_items.len} changed')
			if changed_items.len == 0 {
				done = true
			} else {
				next_pending = []bool{len: items.len}
				mut queued := 0
				mut changed_set := []bool{len: items.len}
				for changed_idx in changed_items {
					changed_set[changed_idx] = true
				}
				for edge in r.ownership_return_edges {
					callee_idx := int(edge >> 32)
					if !changed_set[callee_idx] {
						continue
					}
					caller_idx := int(edge & 0xffff_ffff)
					if !next_pending[caller_idx] {
						next_pending[caller_idx] = true
						queued++
					}
				}
				if queued == 0 {
					done = true
				}
			}
		}
		if round_scope != unsafe { nil } {
			tc.ownership_return_edges = r.ownership_return_edges.clone()
			tc.ownership_prescan_round_promote(r)
			tc.ownership_merge_parallel_check_worker(r)
			check_worker_scope_free(round_scope)
		}
		if done {
			break
		}
		pending = next_pending.clone()
	}
	tc.ownership_return_record_calls = false
	tc.ownership_return_current_item = -1
	tc.ownership_return_item_by_name = map[string]int{}
	tc.ownership_return_edges = []u64{}
	if not_converged_idx >= 0 {
		tc.ownership_report_prescan_no_convergence(items[not_converged_idx], rounds,
			'ownership return-alias inference')
	}
	tc.timing_profile('  [ttime]   ownership return prescan ${rounds} rounds')
}

fn (mut tc TypeChecker) ownership_return_prescan_fn_state_count(name string) int {
	st := tc.ownership_state()
	mut n := if name in st.ownership_fns { 1 } else { 0 }
	decl_file := tc.fn_type_files[name] or { tc.cur_file }
	if st.fresh_array_returns['${name}\x01${decl_file}'] {
		n++
	}
	if st.fresh_string_returns[name] {
		n++
	}
	if st.option_string_returns[name] {
		n++
	}
	n += (st.ownership_fn_returns_param[name] or { []int{} }).len
	n += (st.ownership_fn_array_headers[name] or { []int{} }).len
	n += (st.ownership_fn_return_params[name] or { []OwnershipReturnParamSlot{} }).len
	n += (st.ownership_fn_return_slots[name] or { []int{} }).len
	n += (st.ownership_fn_return_descs[name] or { []OwnershipReturnDescendant{} }).len
	n += (st.ownership_fn_return_param_descs[name] or { []OwnershipReturnParamDescendant{} }).len
	if value := st.ownership_fn_return_fn_values[name] {
		n += 1 + value.len
	}
	return n
}

fn (mut tc TypeChecker) ownership_prescan_fn_return_node(fn_name string, fn_node flat.Node, scan_sum_storage bool) {
	mut st := tc.ownership_state()
	saved_cur_fn := st.cur_fn
	saved_fn_value_vars := st.ownership_fn_value_vars
	st.cur_fn = fn_name
	st.ownership_fn_value_vars = map[string]string{}
	if scan_sum_storage {
		tc.ownership_prescan_sum_local_returns(fn_name, fn_node)
	}
	mut param_names := []string{}
	mut owned_locals := map[string]bool{}
	mut local_types := map[string]Type{}
	for i in 0 .. fn_node.children_count {
		child := tc.a.child_node(&fn_node, i)
		if child.kind == .param {
			param_names << child.value
			child_type := tc.parse_type(child.typ)
			if child.value.len > 0 {
				local_types[child.value] = child_type
			}
			if !tc.autofree_mode && tc.ownership_type_is_owned(child_type) {
				key := '${fn_name}__param_${param_names.len - 1}'
				st.own_summaries()
				st.mark_fn_param_key_owned(key)
				owned_locals[child.value] = true
			}
		}
	}
	saved_map_returns := st.prescan_map_returns
	saved_map_locals := st.prescan_map_locals
	st.prescan_map_locals = []string{}
	st.prescan_map_returns = if tc.autofree_mode && unalias_type(tc.parse_type(fn_node.typ)) is Map {
		.no_return
	} else {
		.not_tracked
	}
	for i in 0 .. fn_node.children_count {
		child_id := tc.a.child(&fn_node, i)
		child := tc.a.nodes[int(child_id)]
		if child.kind == .param {
			continue
		}
		tc.ownership_prescan_returns_in(fn_name, child_id, param_names, mut owned_locals, mut local_types)
		if tc.ownership_stmt_definitely_exits_statement_sequence(child_id) {
			break
		}
	}
	if st.prescan_map_returns == .all_fresh {
		// A returned local is fresh only when the whole function keeps it the owner of a
		// map literal (see ownership_prescan_map_local_stays_fresh).
		check_locals: for name in st.prescan_map_locals {
			mut declared := false
			for i in 0 .. fn_node.children_count {
				if !tc.ownership_prescan_map_local_stays_fresh(tc.a.child(&fn_node, i),
					name, local_types, mut declared)
				{
					st.prescan_map_returns = .not_fresh
					break check_locals
				}
			}
			if !declared {
				st.prescan_map_returns = .not_fresh
				break
			}
		}
	}
	if st.prescan_map_returns == .all_fresh {
		// Like a fresh array, a fresh map root owns its entries. Callers drop the whole map.
		st.own_summaries()
		st.fresh_array_returns['${fn_name}\x01${tc.ownership_fn_decl_file(fn_node)}'] = true
		st.mark_fn_return_owned(fn_name)
		tc.ownership_add_fn_return_slot(fn_name, 0)
	}
	st.prescan_map_returns = saved_map_returns
	st.prescan_map_locals = saved_map_locals
	if return_params := st.ownership_fn_returns_param[fn_name] {
		mut array_headers_only := true
		for i in 0 .. fn_node.children_count {
			child := tc.a.child_node(&fn_node, i)
			if child.kind != .param
				&& !tc.ownership_return_node_uses_only_array_param_headers(*child, fn_name, param_names, local_types) {
				array_headers_only = false
				break
			}
		}
		if array_headers_only {
			for param_idx in return_params {
				tc.ownership_add_fn_return_array_header(fn_name, param_idx)
			}
		}
	}
	if tc.autofree_mode && unalias_type(tc.parse_type(fn_node.typ)) is Array {
		has_return, all_fresh := tc.ownership_prescan_fresh_array_returns(fn_node, local_types)
		if has_return && (all_fresh || tc.ownership_prescan_returns_local_array(fn_node)) {
			st.own_summaries()
			st.fresh_array_returns['${fn_name}\x01${tc.ownership_fn_decl_file(fn_node)}'] = true
			st.mark_fn_return_owned(fn_name)
			tc.ownership_add_fn_return_slot(fn_name, 0)
		}
	}
	if tc.autofree_mode && tc.ownership_return_type_carries_string(tc.parse_type(fn_node.typ)) {
		is_option := !tc.ownership_type_returns_string(tc.parse_type(fn_node.typ))
		saved_prescan_fn := st.fresh_string_prescan_fn
		saved_prescan_node := st.fresh_string_prescan_node
		st.fresh_string_prescan_fn = fn_name
		st.fresh_string_prescan_node = fn_node
		mut has_return, mut all_fresh, mut wraps_buffer := false, false, false
		if !is_option {
			has_return, all_fresh, wraps_buffer = tc.ownership_prescan_fresh_string_returns(fn_node,
				fn_node, local_types)
		}
		if !all_fresh {
			st.option_strings_owned = true
			option_return, option_fresh, _ := tc.ownership_prescan_fresh_string_returns(fn_node,
				fn_node, local_types)
			st.option_strings_owned = false
			if option_return && option_fresh {
				st.own_summaries()
				st.option_string_returns[fn_name] = true
			}
		}
		st.fresh_string_prescan_fn = saved_prescan_fn
		st.fresh_string_prescan_node = saved_prescan_node
		if has_return && all_fresh {
			st.own_summaries()
			st.fresh_string_returns[fn_name] = true
			// A string made over the function's own buffer takes that buffer without a
			// visible allocation in the return, so the call summary records it here.
			if wraps_buffer {
				st.mark_fn_return_owned(fn_name)
				tc.ownership_add_fn_return_slot(fn_name, 0)
			}
		}
	}
	st.cur_fn = saved_cur_fn
	st.ownership_fn_value_vars = saved_fn_value_vars
}

// A fresh array return owns its backing storage as well as its elements. Keep
// mixed and borrowing returns conservative; an owned element alone is not proof
// that the whole returned array can be destroyed.
fn (mut tc TypeChecker) ownership_prescan_fresh_array_returns(node flat.Node, local_types map[string]Type) (bool, bool) {
	if node.kind == .return_stmt {
		if node.children_count != 1 {
			return true, false
		}
		id := tc.ownership_unwrap_expr(tc.a.child(&node, 0))
		expr := tc.a.node(id)
		if expr.kind == .call {
			return true, tc.ownership_prescan_builtin_bytes_call(*expr, local_types)
		}
		if expr.kind !in [.array_literal, .array_init] {
			return true, false
		}
		return true, tc.ownership_prescan_fresh_array_element(id, local_types)
	}
	mut has_return := false
	for i in 0 .. node.children_count {
		child := tc.a.child_node(&node, i)
		if child.kind in [.fn_decl, .fn_literal, .lambda_expr, .defer_stmt] {
			continue
		}
		found, fresh := tc.ownership_prescan_fresh_array_returns(*child, local_types)
		if !fresh {
			return true, false
		}
		has_return = has_return || found
	}
	return has_return, true
}

// A parallel worker may check a caller before the function that builds the array.
// Recognize a single local with fresh storage, appended to and returned at the end.
// When the elements own storage, the local must start empty or with fresh elements,
// and every appended value must be fresh too.
fn (mut tc TypeChecker) ownership_prescan_returns_local_array(fn_node flat.Node) bool {
	if fn_node.children_count < 2 {
		return false
	}
	last := tc.a.child_node(&fn_node, fn_node.children_count - 1)
	if last.kind != .return_stmt || last.children_count != 1 {
		return false
	}
	result := tc.a.child_node(last, 0)
	if result.kind != .ident {
		return false
	}
	mut declared := false
	mut elems_need_proof := false
	mut call_locals := false
	// The parameters and the locals declared so far type the fields, elements and loops
	// that the appends read.
	mut local_types := map[string]Type{}
	for i in 0 .. fn_node.children_count {
		param := tc.a.child_node(&fn_node, i)
		if param.kind == .param && param.value.len > 0 {
			local_types[param.value] = tc.parse_type(param.typ)
		}
	}
	for i in 0 .. fn_node.children_count - 1 {
		child := tc.a.child_node(&fn_node, i)
		if child.kind == .decl_assign && child.children_count == 2
			&& tc.ownership_expr_names_local(tc.a.child(child, 0), result.value) {
			mut rhs := tc.a.child(child, 1)
			// A cast to an alias of the array (`Columns([]Column{})`) is the same array.
			rhs_node := tc.a.node(tc.ownership_unwrap_expr(rhs))
			if rhs_node.kind == .cast_expr && rhs_node.children_count == 1 {
				rhs = tc.a.child(rhs_node, 0)
			}
			if declared || tc.a.node(rhs).kind !in [.array_init, .array_literal]
				|| !tc.ownership_array_uses_only_append(*tc.a.node(rhs), result.value, false) {
				return false
			}
			mut typ := unalias_type(tc.resolve_type(rhs))
			if typ is Array && typ.elem_type is Unknown {
				// The elements can read parameters, which have no scope yet. The array
				// is the result of the function, so that has its type.
				typ = unalias_type(tc.parse_type(fn_node.typ))
			}
			if typ !is Array || typ.elem_type is Unknown {
				return false
			}
			// The caller frees the elements with the array, so each one must be new
			// storage that nothing else keeps.
			elems_need_proof = tc.ownership_type_requires_destruction(typ.elem_type)
			if elems_need_proof {
				mut seen := map[u32]bool{}
				call_locals = tc.ownership_prescan_append_can_clone(typ.elem_type, mut seen)
			}
			if elems_need_proof && !tc.ownership_prescan_array_starts_empty(rhs)
				&& !tc.ownership_prescan_fresh_array_element(rhs, local_types) {
				return false
			}
			declared = true
		} else if !tc.ownership_array_uses_only_append(*child, result.value, declared) {
			return false
		} else if elems_need_proof
			&& !tc.ownership_prescan_appends_are_fresh(fn_node, *child, result.value, call_locals, []string{}, local_types) {
			return false
		}
		if child.kind == .decl_assign && child.children_count == 2 {
			lhs := tc.a.child_node(child, 0)
			if lhs.kind == .ident && lhs.value.len > 0 && lhs.value != '_' {
				if typ := tc.ownership_prescan_declared_type(tc.a.child(child, 1), local_types) {
					local_types[lhs.value] = typ
				} else {
					local_types.delete(lhs.value)
				}
			}
		}
	}
	return declared
}

// ownership_prescan_array_is_empty reports `[]`, `[]T{}` or `[]T{cap: n}`.
fn (tc &TypeChecker) ownership_prescan_array_is_empty(id flat.NodeId) bool {
	node := tc.a.node(tc.ownership_unwrap_expr(id))
	return (node.kind == .array_literal && node.children_count == 0)
		|| tc.ownership_prescan_array_starts_empty(id)
}

// ownership_prescan_array_method_receiver returns the method of `callee` when it is a builtin
// array method on the local `name` that only reorders its elements: `reverse_in_place`,
// `sort` or `sort_with_compare`. `prepend` and `insert` are not, because unlike `<<` they
// store the value without cloning it.
fn (tc &TypeChecker) ownership_prescan_array_method_receiver(callee flat.Node, name string) string {
	if callee.kind != .selector || callee.children_count != 1
		|| callee.value !in ['reverse_in_place', 'sort', 'sort_with_compare'] {
		return ''
	}
	recv := tc.a.child_node(&callee, 0)
	if recv.kind != .ident || recv.value != name {
		return ''
	}
	return callee.value
}

// ownership_prescan_array_starts_empty reports `[]T{}` or `[]T{cap: n}`: an array
// with no elements.
fn (tc &TypeChecker) ownership_prescan_array_starts_empty(id flat.NodeId) bool {
	node := tc.a.node(tc.ownership_unwrap_expr(id))
	if node.kind != .array_init {
		return false
	}
	for i in 0 .. node.children_count {
		field := tc.a.child_node(node, i)
		if field.kind != .field_init || field.value != 'cap' {
			return false
		}
	}
	return true
}

// ownership_prescan_appends_are_fresh reports whether every `name << value` in
// `node` appends a value that ownership_prescan_fresh_array_element proves new, or
// the value binding of an enclosing `for v in container` loop (`loop_values`).
// Autofree drops that binding at the end of each iteration, so the append stores
// a clone of it, and the array owns the clone alone. `loop_types` has the types of
// the loop values that the prescan can resolve, for the fields they read.
// `call_locals` allows a local set from a call too (see ownership_prescan_append_can_clone).
fn (mut tc TypeChecker) ownership_prescan_appends_are_fresh(fn_node flat.Node, node flat.Node, name string, call_locals bool, loop_values []string, loop_types map[string]Type) bool {
	if node.kind == .infix && node.op == .left_shift && node.children_count == 2 {
		lhs := tc.a.child_node(&node, 0)
		if lhs.kind == .ident && lhs.value == name {
			rhs_id := tc.a.child(&node, 1)
			rhs := tc.a.node(tc.ownership_unwrap_expr(rhs_id))
			if rhs.kind == .ident && rhs.value in loop_values {
				return true
			}
			return tc.ownership_prescan_appended_value_is_fresh(rhs_id, loop_values, loop_types)
		}
	}
	if node.kind in [.fn_literal, .lambda_expr] {
		return tc.ownership_prescan_appends_are_fresh_in_children(fn_node, node, name, call_locals, []string{},
			map[string]Type{})
	}
	if node.kind == .for_in_stmt {
		// A binding of this loop shadows an outer loop value with the same name.
		mut inner := []string{}
		for v in loop_values {
			mut shadowed := false
			for i in 0 .. int_min(2, node.children_count) {
				binding := tc.a.child_node(&node, i)
				if binding.kind == .ident && binding.value == v {
					shadowed = true
				}
			}
			if !shadowed {
				inner << v
			}
		}
		mut inner_types := loop_types.clone()
		for i in 0 .. int_min(2, node.children_count) {
			binding := tc.a.child_node(&node, i)
			if binding.kind == .ident {
				inner_types.delete(binding.value)
			}
		}
		if value := tc.ownership_prescan_for_in_value_binding(fn_node, node, loop_types) {
			inner << value
			if container := tc.ownership_prescan_loop_container_type(fn_node, tc.a.child(&node,
				2), loop_types)
			{
				if elem_type := ownership_container_value_type(container) {
					// The map only lends the type to the walk below.
					inner_types[value] = unsafe { elem_type }
				}
				// The index of `for i, v in arr` or the key of `for k, v in m`.
				key := tc.a.child_node(&node, 0)
				if key.kind == .ident && key.value.len > 0 && key.value != value {
					clean := unalias_type(unwrap_pointer(container))
					if clean is Array {
						inner_types[key.value] = unsafe { builtin_int_type }
					} else if clean is Map {
						inner_types[key.value] = unsafe { clean.key_type }
					}
				}
			}
		}
		return tc.ownership_prescan_appends_are_fresh_in_children(fn_node, node, name, call_locals, inner,
			inner_types)
	}
	if binding := tc.ownership_prescan_if_guard_fresh_binding(node) {
		// Like a loop value, autofree drops the binding at the end of its branch, so
		// the append stores a clone of it.
		mut inner := loop_values.filter(it != binding)
		inner << binding
		mut inner_types := loop_types.clone()
		inner_types.delete(binding)
		return tc.ownership_prescan_appends_are_fresh_in_children(fn_node, node, name, call_locals, inner,
			inner_types)
	}
	return tc.ownership_prescan_appends_are_fresh_in_children(fn_node, node, name, call_locals, loop_values,
		loop_types)
}

// ownership_prescan_appended_value_is_fresh reports an appended value that the array owns
// alone: a new value, a field or an element that the append clones (or moves out of a local),
// or a struct update of a loop or guard binding, whose base the update clones.
fn (mut tc TypeChecker) ownership_prescan_appended_value_is_fresh(id flat.NodeId, loop_values []string, loop_types map[string]Type) bool {
	if tc.ownership_prescan_is_projection(id, loop_types) {
		return true
	}
	node := tc.a.node(tc.ownership_unwrap_expr(id))
	if node.kind == .assoc && node.children_count > 0 {
		base := tc.a.node(tc.ownership_unwrap_expr(tc.a.child(node, 0)))
		if base.kind == .ident && base.value in loop_values {
			for i in 1 .. node.children_count {
				field := tc.a.child_node(node, i)
				if field.kind != .field_init || field.children_count != 1
					|| !tc.ownership_prescan_appended_field_is_fresh(tc.a.child(field, 0), loop_values, loop_types) {
					return false
				}
			}
			return true
		}
	}
	if node.kind == .struct_init && unalias_type(tc.resolve_type(id)) is Struct {
		for i in 0 .. node.children_count {
			field := tc.a.child_node(node, i)
			if field.kind != .field_init || field.children_count != 1
				|| !tc.ownership_prescan_appended_field_is_fresh(tc.a.child(field, 0), loop_values, loop_types) {
				return false
			}
		}
		return true
	}
	return tc.ownership_prescan_fresh_array_element(id, loop_types)
}

// ownership_prescan_appended_field_is_fresh reports whether the value of a field of a struct
// literal that is appended is new storage: a fresh value, a loop binding, a field of a
// loop binding or of a local, or an `if` whose branches are all one of these. A struct
// literal moves a loop binding, and clones a field that it does not move (see
// clone_borrowed_storage_projection).
fn (mut tc TypeChecker) ownership_prescan_appended_field_is_fresh(id flat.NodeId, loop_values []string, loop_types map[string]Type) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	node := tc.a.node(clean_id)
	if node.kind == .if_expr {
		if node.children_count < 3 {
			return false
		}
		then_tail := tc.branch_tail_expr_id(tc.a.child(node, 1))
		else_id := tc.a.child(node, 2)
		else_tail := if tc.valid_node_id(else_id) && tc.a.node(else_id).kind == .if_expr {
			else_id
		} else {
			tc.branch_tail_expr_id(else_id)
		}
		return tc.valid_node_id(then_tail) && tc.valid_node_id(else_tail)
			&& tc.ownership_prescan_appended_field_is_fresh(then_tail, loop_values, loop_types)
			&& tc.ownership_prescan_appended_field_is_fresh(else_tail, loop_values, loop_types)
	}
	if node.kind == .ident && node.value in loop_values {
		return true
	}
	if tc.ownership_prescan_is_projection(clean_id, loop_types) {
		root := tc.ownership_prescan_projection_root(clean_id)
		if root in loop_values || root in loop_types {
			return true
		}
	}
	if node.kind == .struct_init {
		return tc.ownership_prescan_appended_value_is_fresh(clean_id, loop_values, loop_types)
	}
	return tc.ownership_prescan_fresh_array_element(clean_id, loop_types)
}

// ownership_prescan_projection_root is the name that the projection `a.b[i].c` starts at.
fn (tc &TypeChecker) ownership_prescan_projection_root(id flat.NodeId) string {
	mut cur := tc.ownership_unwrap_expr(id)
	for tc.valid_node_id(cur) {
		node := tc.a.node(cur)
		if node.kind == .ident {
			return node.value
		}
		if node.kind !in [.selector, .index] || node.children_count == 0 {
			return ''
		}
		cur = tc.ownership_unwrap_expr(tc.a.child(node, 0))
	}
	return ''
}

// ownership_prescan_append_can_clone reports whether an append of a `typ` stores a clone that
// shares no owned storage with the appended local. The default clone shares the storage of an
// interface, and of a struct with a custom `free()` and no `clone()`, so a local that is also
// stored elsewhere, or appended twice, would then have two owners. This is an allowlist: a sum
// type, a union and a struct with its own `clone()` are not proved, so their arrays leak.
fn (tc &TypeChecker) ownership_prescan_append_can_clone(typ Type, mut seen map[u32]bool) bool {
	match typ {
		String {
			return true
		}
		Alias, OptionType {
			return tc.ownership_prescan_append_can_clone(typ.base_type, mut seen)
		}
		Array, ArrayFixed {
			return tc.ownership_prescan_append_can_clone(typ.elem_type, mut seen)
		}
		Map {
			return tc.ownership_prescan_append_can_clone(typ.key_type, mut seen)
				&& tc.ownership_prescan_append_can_clone(typ.value_type, mut seen)
		}
		Struct {
			name_id := typ.source_type_id()
			if seen[name_id] {
				return true
			}
			seen[name_id] = true
			if name_id in tc.unions || tc.ownership_type_has_explicit_drop(name_id)
				|| tc.ownership_type_has_clone_method(typ) {
				return false
			}
			for field in tc.struct_fields_for_type(name_id) {
				if !tc.ownership_prescan_append_can_clone(field.typ, mut seen) {
					return false
				}
			}
			return true
		}
		Unknown, Interface, SumType, ResultType {
			return false
		}
		else {
			// Scalars, and references that neither a clone nor a drop follows.
			return !tc.ownership_type_requires_destruction(typ)
		}
	}
}

// ownership_prescan_call_decl_bindings returns the names that `x := f()` or
// `a, b := f()` declares. Like the binding of `if v := f() {`, autofree either
// drops each one at the end of its block or borrows it, so an append clones it if
// the element type can be cloned (see ownership_prescan_append_can_clone).
fn (tc &TypeChecker) ownership_prescan_call_decl_bindings(node flat.Node) []string {
	if node.kind != .decl_assign || node.children_count < 2 {
		return []string{}
	}
	rhs_id := tc.a.child(&node, 1)
	// Three or more children are a multi-return call, not pairs like `a, b := x, y`.
	if node.children_count > 2 && tc.resolve_type(rhs_id) !is MultiReturn {
		return []string{}
	}
	if tc.a.node(tc.ownership_unwrap_expr(rhs_id)).kind != .call {
		return []string{}
	}
	mut names := []string{}
	for i in 0 .. node.children_count {
		lhs := tc.a.child_node(&node, i)
		if i != 1 && lhs.kind == .ident && lhs.value.len > 0 && lhs.value != '_' {
			names << lhs.value
		}
	}
	return names
}

// ownership_prescan_if_guard_fresh_binding returns the binding of `if v := f() {`. Autofree
// either drops it at the end of its branch or borrows it, so an append clones it.
fn (mut tc TypeChecker) ownership_prescan_if_guard_fresh_binding(node flat.Node) ?string {
	if node.kind != .if_expr || node.children_count < 2 {
		return none
	}
	cond := tc.a.child_node(&node, 0)
	if cond.kind != .decl_assign || cond.children_count != 2 {
		return none
	}
	lhs := tc.a.child_node(cond, 0)
	if lhs.kind != .ident || lhs.value.len == 0 || lhs.value == '_' {
		return none
	}
	call := tc.a.node(tc.ownership_unwrap_expr(tc.a.child(cond, 1)))
	if call.kind != .call {
		return none
	}
	return lhs.value
}

fn (mut tc TypeChecker) ownership_prescan_appends_are_fresh_in_children(fn_node flat.Node, node flat.Node, name string, call_locals bool, loop_values []string, loop_types map[string]Type) bool {
	// The types of the locals declared so far, for the fields, elements and loops that
	// later statements read. Copied from `loop_types` at the first declaration.
	mut scope_types := map[string]Type{}
	mut has_scope_types := false
	mut values := loop_values
	for i in 0 .. node.children_count {
		child := tc.a.child_node(&node, i)
		// The condition of `if v := f() {` declares the guard binding itself.
		if child.kind == .decl_assign && !(node.kind == .if_expr && i == 0) {
			if !has_scope_types {
				scope_types = loop_types.clone()
				has_scope_types = true
			}
			if values.len > 0 {
				// `v := ...` shadows the loop value.
				for v in values {
					if tc.ownership_subtree_rebinds_parameter(tc.a.child(&node, i), v) {
						scope_types.delete(v)
					}
				}
				values = values.filter(!tc.ownership_subtree_rebinds_parameter(tc.a.child(&node,
					i), it))
			}
			// Like a loop value, a local set from a call is dropped at the end of its
			// block (or borrows), so an append clones it, or moves it out of the local.
			if call_locals {
				bindings := tc.ownership_prescan_call_decl_bindings(*child).filter(it != name)
				if bindings.len > 0 {
					// A copy, because values can still be the caller's loop_values.
					values = values.clone()
					values << bindings
				}
			}
			if child.children_count == 2 {
				lhs := tc.a.child_node(child, 0)
				if lhs.kind == .ident && lhs.value.len > 0 && lhs.value != '_' {
					if typ := tc.ownership_prescan_declared_type(tc.a.child(child, 1),
						scope_types)
					{
						scope_types[lhs.value] = typ
					} else {
						scope_types.delete(lhs.value)
					}
				}
			}
		}
		if has_scope_types {
			if !tc.ownership_prescan_appends_are_fresh(fn_node, *child, name, call_locals, values, scope_types) {
				return false
			}
		} else if !tc.ownership_prescan_appends_are_fresh(fn_node, *child, name, call_locals, values,
			loop_types) {
			return false
		}
	}
	return true
}

// ownership_prescan_declared_type is the type of the value of `x := value` while the body is
// not checked yet: a field or an element of a typed local, or the return type of a call.
fn (mut tc TypeChecker) ownership_prescan_declared_type(id flat.NodeId, local_types map[string]Type) ?Type {
	if typ := tc.ownership_prescan_projection_type(id, local_types) {
		return typ
	}
	node := tc.a.node(tc.ownership_unwrap_expr(id))
	if node.kind == .call {
		info := tc.ownership_prescan_call_info(*node, local_types)?
		if info.return_type !is Unknown {
			return info.return_type
		}
	}
	return none
}

// ownership_container_value_type returns the type of the values of an array or a map.
fn ownership_container_value_type(container Type) ?Type {
	clean := unalias_type(unwrap_pointer(container))
	if clean is Array {
		return clean.elem_type
	}
	if clean is Map {
		return clean.value_type
	}
	return none
}

// ownership_prescan_for_in_value_binding returns the immutable value binding of
// `for v in arr`, `for i, v in arr` or `for k, v in m`, over an array or a map.
fn (mut tc TypeChecker) ownership_prescan_for_in_value_binding(fn_node flat.Node, node flat.Node, local_types map[string]Type) ?string {
	if node.kind != .for_in_stmt || node.value != '3' || node.op == .amp || node.children_count < 3 {
		return none
	}
	key_id := tc.a.child(&node, 0)
	val_id := tc.a.child(&node, 1)
	binding_id := if tc.valid_node_id(val_id) { val_id } else { key_id }
	if !tc.valid_node_id(binding_id) {
		return none
	}
	binding := tc.a.node(binding_id)
	if binding.kind != .ident || binding.value.len == 0 || binding.value == '_' {
		return none
	}
	container := unalias_type(unwrap_pointer(tc.ownership_prescan_loop_container_type(fn_node,
		tc.a.child(&node, 2), local_types)?))
	if container !is Array && container !is Map {
		return none
	}
	return binding.value
}

// ownership_prescan_loop_container_type is the type of the container of a `for in` loop: a
// parameter or a field of one, or a local that the prescan has a type for.
fn (mut tc TypeChecker) ownership_prescan_loop_container_type(fn_node flat.Node, id flat.NodeId, local_types map[string]Type) ?Type {
	if typ := tc.ownership_prescan_container_type(fn_node, id) {
		return typ
	}
	return tc.ownership_prescan_projection_type(id, local_types)
}

// ownership_prescan_container_type returns the type of a parameter of `fn_node`, or of a
// field of a struct parameter (`f.items`), read by `id` while the body is not checked yet.
fn (mut tc TypeChecker) ownership_prescan_container_type(fn_node flat.Node, id flat.NodeId) ?Type {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return none
	}
	node := tc.a.node(clean_id)
	if node.kind != .selector || node.children_count == 0 || node.value.len == 0
		|| tc.resolve_type(clean_id) !is Unknown {
		return tc.ownership_prescan_param_value_type(fn_node, clean_id, 0)
	}
	base := tc.ownership_prescan_param_value_type(fn_node, tc.a.child(node, 0), 0)?
	clean := unalias_type(unwrap_pointer(base))
	if clean !is Struct {
		return none
	}
	return tc.struct_field_type(clean.source_type_id(), node.value)
}

// An earlier return, alias or reassignment invalidates the freshness proof.
fn (tc &TypeChecker) ownership_array_uses_only_append(node flat.Node, name string, declared bool) bool {
	if node.kind == .return_stmt {
		// An early `return []` gives the caller a new empty array instead.
		return node.children_count == 1
			&& tc.ownership_prescan_array_is_empty(tc.a.child(&node, 0))
	}
	if node.kind in [.ident, .param] && node.value == name {
		return false
	}
	for i in 0 .. node.children_count {
		child := tc.a.child_node(&node, i)
		if declared && i == 0 && node.kind == .infix && node.op == .left_shift
			&& child.kind == .ident && child.value == name {
			continue
		}
		if declared && i == 0 && node.kind == .call
			&& tc.ownership_prescan_array_method_receiver(*child, name) != '' {
			continue
		}
		if !tc.ownership_array_uses_only_append(*child, name, declared) {
			return false
		}
	}
	return true
}

// ownership_type_returns_string reports a function return type whose success value is a
// string: `string` or `!string`. A result return of an error carries no string, so the
// string return prescan treats those returns as neutral.
fn (tc &TypeChecker) ownership_type_returns_string(typ Type) bool {
	clean := unalias_type(typ)
	match clean {
		String {
			return true
		}
		ResultType {
			return unalias_type(clean.base_type) is String
		}
		else {
			return false
		}
	}
}

// ownership_return_type_carries_string reports whether the success value of a return type
// is a string, including when it is stored in an Option or Result wrapper: `string`,
// `?string` or `!string`. A returned by-value string parameter is copied for all of them,
// because the caller keeps and frees its argument either way.
fn (tc &TypeChecker) ownership_return_type_carries_string(typ Type) bool {
	clean := unalias_type(typ)
	match clean {
		String {
			return true
		}
		OptionType, ResultType {
			return unalias_type(clean.base_type) is String
		}
		else {
			return false
		}
	}
}

// ownership_prescan_fresh_string_returns reports whether a function returns, and whether each
// of its returns is a literal or a string that the return expression itself allocates: a
// concatenation or an interpolation. A literal's free is a no-op, so such a result can be
// released by a caller that only reads it. The third result reports a return that wraps a
// buffer the function allocated itself (see ownership_string_wraps_fresh_local_buffer).
// A returned expression can contain further returns, such as `return if a { x := f() or {
// return b } g(x) } else { '' }`, and each of those must be new as well.
fn (mut tc TypeChecker) ownership_prescan_fresh_string_returns(fn_node flat.Node, node flat.Node, local_types map[string]Type) (bool, bool, bool) {
	if node.kind == .return_stmt {
		if node.children_count != 1 {
			return true, false, false
		}
		expr_id := tc.ownership_unwrap_unsafe_value(tc.a.child(&node, 0))
		nested_return, nested_fresh, nested_wraps := tc.ownership_prescan_fresh_string_returns(fn_node,
			*tc.a.child_node(&node, 0), local_types)
		if !nested_fresh {
			return true, false, false
		}
		if tc.ownership_prescan_return_carries_no_string(expr_id) {
			return nested_return, true, nested_wraps
		}
		// A returned string constant is cloned for the caller (see
		// ownership_expr_reads_const_storage), so the caller owns the result. An `unsafe`
		// block around it returns the constant itself.
		if tc.autofree_mode
			&& tc.ownership_prescan_returns_const_string(fn_node, tc.a.child(&node, 0)) {
			return true, true, false
		}
		if tc.ownership_expr_is_fresh_string_in(expr_id, unalias_type(tc.parse_type(fn_node.typ)) !is String,
			local_types)
			|| tc.ownership_prescan_param_interp_allocates(fn_node, expr_id)
			|| tc.ownership_prescan_param_str_call(fn_node, expr_id)
			|| tc.ownership_prescan_returns_value_param_field(fn_node, expr_id)
			|| tc.ownership_prescan_unresolved_string_concat(fn_node, expr_id)
			|| tc.ownership_prescan_builtin_join_call(expr_id, local_types)
			|| tc.ownership_prescan_method_of_call_result(expr_id, local_types)
			|| (tc.autofree_mode && tc.ownership_fresh_string_conditional(expr_id))
			|| (tc.autofree_mode && tc.ownership_returns_param_copy_local(fn_node, expr_id, local_types)) {
			// A returned call result that already owns its storage carries that
			// ownership to the caller, who must release it. A literal needs none.
			return true, true, nested_wraps || tc.ownership_prescan_expr_carries_owner(expr_id)
				|| (tc.autofree_mode && tc.ownership_fresh_string_conditional(expr_id))
		}
		wraps_buffer := tc.ownership_string_wraps_fresh_local_buffer(fn_node, expr_id)
		return true, wraps_buffer, nested_wraps || wraps_buffer
	}
	mut has_return := false
	mut wraps_buffer := false
	for i in 0 .. node.children_count {
		child := tc.a.child_node(&node, i)
		if child.kind in [.fn_decl, .fn_literal, .lambda_expr, .defer_stmt] {
			continue
		}
		found, fresh, wraps := tc.ownership_prescan_fresh_string_returns(fn_node, *child,
			local_types)
		if !fresh {
			return true, false, false
		}
		has_return = has_return || found
		wraps_buffer = wraps_buffer || wraps
	}
	return has_return, true, wraps_buffer
}

// ownership_prescan_method_of_call_result reports a method of a call result, such as
// `c.name().plain()`, that returns a new string. The prescan has no types yet, so the
// receiver's type is the declared result type of the inner call.
fn (mut tc TypeChecker) ownership_prescan_method_of_call_result(id flat.NodeId, local_types map[string]Type) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.node(clean_id)
	if node.kind != .call || node.children_count == 0 {
		return false
	}
	callee := tc.a.child_node(node, 0)
	if callee.kind != .selector || callee.children_count == 0
		|| tc.a.child_node(callee, 0).kind != .call {
		return false
	}
	info := tc.ownership_prescan_call_info(*node, local_types) or { return false }
	return unalias_type(info.return_type) is String
		&& tc.ownership_fn_returns_fresh_string(info.name)
}

// ownership_prescan_builtin_join_call reports a call of the builtin `[]string.join`, such as
// `parts.join(', ')` of a local array, which builds a new string. The prescan resolves the
// receiver from the prescanned local types, because the body is not checked yet.
fn (mut tc TypeChecker) ownership_prescan_builtin_join_call(id flat.NodeId, local_types map[string]Type) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.node(clean_id)
	if node.kind != .call || node.children_count == 0 {
		return false
	}
	callee := tc.a.child_node(node, 0)
	if callee.kind != .selector || callee.value != 'join' || callee.children_count == 0 {
		return false
	}
	recv_id := tc.a.child(callee, 0)
	recv_type := local_types[tc.ownership_expr_ident_name(recv_id)] or { tc.resolve_type(recv_id) }
	clean := unalias_type(recv_type)
	return clean is Array && unalias_type(clean.elem_type) is String
		&& tc.ownership_fn_declared_in_builtin('[]string.join')
}

// ownership_prescan_unresolved_string_concat reports a returned `a + b` of a function that
// returns `string` (or `?string`, `!string`), when the prescan cannot resolve its type yet. A
// field of the receiver or a parameter (`t.name + i.str()`) has no type before the body is
// checked. The builtin concatenation always allocates. An overloaded `+` returns its own named
// type, so a return type of exactly `string` excludes it, as do operands of another known type.
fn (mut tc TypeChecker) ownership_prescan_unresolved_string_concat(fn_node flat.Node, id flat.NodeId) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.node(clean_id)
	if node.kind != .infix || node.op != .plus || node.children_count != 2
		|| tc.resolve_type(clean_id) !is Unknown {
		return false
	}
	for i in 0 .. 2 {
		operand := tc.resolve_type(tc.a.child(node, i))
		if operand !is Unknown && operand !is String {
			return false
		}
	}
	ret := tc.parse_type(fn_node.typ)
	return match ret {
		String { true }
		OptionType { ret.base_type is String }
		ResultType { ret.base_type is String }
		else { false }
	}
}

// ownership_prescan_returns_const_string reports a return of a module constant of type string
// that the body check clones for the caller. The specialized bodies of a generic function or of
// a method of a generic type return the constant itself. No scope has the locals of the body
// yet, so a name that the function declares anywhere counts as a local.
fn (mut tc TypeChecker) ownership_prescan_returns_const_string(fn_node flat.Node, id flat.NodeId) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) { return false }
	node := tc.a.node(clean_id)
	if node.kind != .ident || !tc.ownership_ident_names_const(node.value) { return false }
	// Main constants have bare keys, which other modules do not see.
	key := tc.const_key_for_name(node.value) or { return false }
	typ := tc.const_types[key] or { return false }
	return unalias_type(typ) is String && tc.infer_decl_generic_param_ids(fn_node).len == 0
		&& !tc.ownership_fn_declares_local(fn_node, node.value)
}

// ownership_fn_declares_local reports whether `fn_node` has a parameter, a closure capture or
// a local called `name`, which includes the payload that a match pattern binds.
fn (tc &TypeChecker) ownership_fn_declares_local(fn_node flat.Node, name string) bool {
	for i in 0 .. fn_node.children_count {
		child_id := tc.a.child(&fn_node, i)
		child := tc.a.node(child_id)
		if (child.kind == .ident && child.value == name)
			|| tc.ownership_subtree_has_param(child_id, name)
			|| tc.ownership_subtree_rebinds_parameter(child_id, name) {
			return true
		}
	}
	return false
}

// ownership_subtree_has_param reports a parameter or a match payload binding called `name`
// outside nested functions.
fn (tc &TypeChecker) ownership_subtree_has_param(id flat.NodeId, name string) bool {
	if !tc.valid_node_id(id) { return false }
	node := tc.a.node(id)
	if node.kind in [.fn_literal, .lambda_expr] { return false }
	if node.kind == .param && node.value == name { return true }
	for i in 0 .. node.children_count {
		if tc.ownership_subtree_has_param(tc.a.child(node, i), name) { return true }
	}
	return false
}

// ownership_prescan_return_carries_no_string reports a `return error(...)`, `return none` or
// `return <none>` that produces no string value, so a string return prescan counts it as
// neutral instead of as a return of a non-fresh string.
fn (mut tc TypeChecker) ownership_prescan_return_carries_no_string(id flat.NodeId) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.node(clean_id)
	if node.kind == .none_expr {
		return true
	}
	return node.kind == .call && tc.ownership_call_is_builtin_error_ctor(clean_id, tc.cur_module)
}

// ownership_prescan_expr_carries_owner reports a call whose result is already an
// owner: the callee either transfers its own fresh storage or a function the
// prescan recorded as returning owned values. Resolving the callee records the
// dependency that rescans the caller once the callee's summary changes.
fn (mut tc TypeChecker) ownership_prescan_expr_carries_owner(id flat.NodeId) bool {
	node := tc.a.node(id)
	if node.kind != .call {
		return false
	}
	if info := tc.ownership_prescan_call_info(*node, map[string]Type{}) {
		st := tc.ownership_state()
		return info.name in st.ownership_fns || tc.ownership_fn_returns_fresh_string(info.name)
			|| tc.ownership_interface_method_returns_owned(info.name)
	}
	return false
}

// ownership_prescan_param_interp_allocates reports a single-part interpolation, such as
// `'${n}'` or `'${counts[key]}'`, whose part is a parameter of `fn_node` or an element of
// one, and whose type has a builtin `str()` that allocates. The return prescan runs before
// the body is checked, so the part's type comes from the parameter declaration.
fn (mut tc TypeChecker) ownership_prescan_param_interp_allocates(fn_node flat.Node, id flat.NodeId) bool {
	mut cur := id
	for tc.valid_node_id(cur) && tc.a.node(cur).kind == .paren && tc.a.node(cur).children_count > 0 {
		cur = tc.a.child(tc.a.node(cur), 0)
	}
	if !tc.valid_node_id(cur) {
		return false
	}
	node := tc.a.node(cur)
	if node.kind != .string_interp || node.children_count != 1 {
		return false
	}
	mut part_id := tc.a.child(node, 0)
	part := tc.a.node(part_id)
	if part.kind == .directive && part.value_text() == 'string_interp_format'
		&& part.children_count > 0 {
		part_id = tc.a.child(part, 0)
	}
	typ := tc.ownership_prescan_param_value_type(fn_node, part_id, 0) or { return false }
	return tc.ownership_interp_part_str_is_new(typ, 0)
}

// ownership_prescan_param_str_call reports a builtin `.str()` of a number parameter of
// `fn_node`, as in `return n.str()`, which always allocates a new string. The prescan runs
// before the body is checked, so the receiver's type comes from the declaration.
fn (mut tc TypeChecker) ownership_prescan_param_str_call(fn_node flat.Node, id flat.NodeId) bool {
	cur := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(cur) {
		return false
	}
	node := tc.a.node(cur)
	if node.kind != .call || node.children_count != 1 {
		return false
	}
	callee := tc.a.child_node(node, 0)
	if callee.kind != .selector || callee.value != 'str' || callee.children_count != 1 {
		return false
	}
	typ := tc.ownership_prescan_param_value_type(fn_node, tc.a.child(callee, 0), 0) or {
		return false
	}
	type_name := resolve_type_name_for_method(typ)
	return type_name != 0
		&& tc.ownership_builtin_fresh_copy_call_name('${flat.source_type_name(type_name)}.str')
}

// ownership_prescan_returns_value_param_field reports a return of a field of a by-value
// struct parameter or receiver of `fn_node`, as in `fn (b Borrowed) str() string { return
// b.name }`. Under -autofree such a parameter borrows the caller's storage, so the checker
// clones the returned field (ownership_mark_returned_value_param_projection) and the caller
// receives a new string.
fn (mut tc TypeChecker) ownership_prescan_returns_value_param_field(fn_node flat.Node, id flat.NodeId) bool {
	if !tc.autofree_mode || fn_node.skip_ownership_drops() {
		return false
	}
	mut cur := id
	for tc.valid_node_id(cur) && tc.a.node(cur).kind == .paren && tc.a.node(cur).children_count > 0 {
		cur = tc.a.child(tc.a.node(cur), 0)
	}
	if !tc.valid_node_id(cur) {
		return false
	}
	node := tc.a.node(cur)
	if node.kind != .selector || node.value.len == 0 || node.children_count != 1 {
		return false
	}
	base := tc.a.child_node(node, 0)
	if base.kind != .ident || base.value.len == 0 {
		return false
	}
	for i in 0 .. fn_node.children_count {
		param := tc.a.child_node(&fn_node, i)
		if param.kind == .param && param.value == base.value {
			return !param.is_mut && param.op != .amp
				&& unalias_type(tc.parse_type(param.typ)) is Struct
		}
	}
	return false
}

// ownership_prescan_param_value_type returns the type of a parameter of `fn_node` read by
// `id`, directly or through an array or map index, while the body is not checked yet.
fn (mut tc TypeChecker) ownership_prescan_param_value_type(fn_node flat.Node, id flat.NodeId, depth int) ?Type {
	if depth > 8 || !tc.valid_node_id(id) {
		return none
	}
	typ := tc.resolve_type(id)
	if typ !is Unknown {
		return typ
	}
	node := tc.a.node(id)
	match node.kind {
		.paren {
			if node.children_count == 0 {
				return none
			}
			return tc.ownership_prescan_param_value_type(fn_node, tc.a.child(node, 0), depth + 1)
		}
		.ident {
			for i in 0 .. fn_node.children_count {
				param := tc.a.child_node(&fn_node, i)
				if param.kind == .param && param.value == node.value && node.value.len > 0 {
					return tc.parse_type(param.typ)
				}
			}
			return none
		}
		.index {
			if node.value == 'range' || node.children_count < 2 {
				return none
			}
			container := tc.ownership_prescan_param_value_type(fn_node, tc.a.child(node, 0),
				depth + 1)?
			clean := unalias_type(container)
			match clean {
				Array { return *clean.elem_type }
				Map { return *clean.value_type }
				else { return none }
			}
		}
		else {
			return none
		}
	}
}

// ownership_string_wraps_fresh_local_buffer reports whether `id` makes a string with
// `vstring`, `vstring_with_len` or `tos`..`tos5` over a local that the function itself
// fills with a new allocation. These constructors reuse the buffer instead of copying it,
// so every other use of the local must be one that cannot keep the pointer: see
// ownership_buffer_uses_are_local.
fn (tc &TypeChecker) ownership_string_wraps_fresh_local_buffer(fn_node flat.Node, id flat.NodeId) bool {
	buffer_id := tc.ownership_buffer_string_source(id) or { return false }
	name := tc.a.node(buffer_id).value
	mut decls := 0
	for i in 0 .. fn_node.children_count {
		child_id := tc.a.child(&fn_node, i)
		if tc.a.node(child_id).kind == .param {
			if tc.a.node(child_id).value == name {
				return false
			}
			continue
		}
		if !tc.ownership_buffer_uses_are_local(child_id, name, true, mut decls) {
			return false
		}
	}
	return decls > 0
}

// ownership_returns_param_copy_local reports whether `id` names a local that -autofree
// declares as a copy of a `string` parameter (`mut p := path`), so the function returns new
// storage. The check of the body finds that too, when it moves the local to the caller, but
// a caller can be checked first. Every other mention of the local must be one that cannot
// keep it: see ownership_param_copy_uses. A `@[manualfree]` body, and a function literal
// inside one, makes no copy: its local is the caller's own string.
fn (mut tc TypeChecker) ownership_returns_param_copy_local(fn_node flat.Node, id flat.NodeId, local_types map[string]Type) bool {
	value := tc.ownership_unwrap_unsafe_value(id)
	if !tc.valid_node_id(value) || tc.a.node(value).kind != .ident { return false }
	// cur_fn_node_id is not set during the prescan.
	decl_id := flat.NodeId(tc.ownership_state().return_prescan_decl)
	if fn_node.skip_ownership_drops() || tc.a.node(decl_id).skip_ownership_drops()
		|| tc.declaration_has_attribute(decl_id, 'manualfree')
		|| tc.ownership_fn_keeps_value_semantics(fn_node) {
		return false
	}
	name := tc.a.node(value).value
	mut params := map[string]bool{}
	for i in 0 .. fn_node.children_count {
		child := tc.a.child_node(&fn_node, i)
		if child.kind != .param { continue }
		if child.value == name { return false }
		if !child.is_mut && child.op != .amp && child.typ == flat.source_type_string {
			params[child.value] = true
		}
	}
	if params.len == 0 { return false }
	mut decls := 0
	for i in 0 .. fn_node.children_count {
		child_id := tc.a.child(&fn_node, i)
		if tc.a.node(child_id).kind == .param { continue }
		if !tc.ownership_param_copy_uses(child_id, name, params, local_types, mut decls) {
			return false
		}
	}
	return decls == 1
}

// ownership_param_copy_uses checks every mention of `name` below `id`: its one declaration
// from a `string` parameter, an assignment of a literal, a parameter or a new string, its
// `.len`, and a `return` of it. Any other mention may keep the local, or give it away.
fn (mut tc TypeChecker) ownership_param_copy_uses(id flat.NodeId, name string, params map[string]bool, local_types map[string]Type, mut decls int) bool {
	if !tc.valid_node_id(id) { return true }
	node := tc.a.node(id)
	match node.kind {
		.ident, .param {
			return node.value != name
		}
		.selector {
			// `p.len` only reads the local.
			if node.value == 'len' && node.children_count == 1
				&& tc.ownership_expr_names_local(tc.a.child(node, 0), name) {
				return true
			}
		}
		.decl_assign, .assign {
			if node.children_count == 2 && tc.ownership_expr_names_local(tc.a.child(node, 0), name) {
				rhs_id := tc.a.child(node, 1)
				rhs := tc.a.node(rhs_id)
				if node.kind == .decl_assign {
					decls++
					return rhs.kind == .ident && params[rhs.value]
				}
				if node.op != .assign { return false }
				return rhs.kind == .string_literal || (rhs.kind == .ident && params[rhs.value])
					|| tc.ownership_expr_is_fresh_string(rhs_id)
			}
		}
		.return_stmt {
			if node.children_count == 1 {
				value := tc.ownership_unwrap_unsafe_value(tc.a.child(node, 0))
				if tc.valid_node_id(value) && tc.a.node(value).kind == .ident
					&& tc.a.node(value).value == name {
					return true
				}
			}
		}
		else {}
	}
	for i in 0 .. node.children_count {
		if !tc.ownership_param_copy_uses(tc.a.child(node, i), name, params, local_types, mut decls) {
			return false
		}
	}
	return true
}

// ownership_buffer_string_source returns the plain identifier that a builtin `vstring`,
// `vstring_with_len` or `tos`..`tos5` call in `id` wraps.
fn (tc &TypeChecker) ownership_buffer_string_source(id flat.NodeId) ?flat.NodeId {
	call_id := tc.ownership_unwrap_unsafe_value(id)
	if !tc.valid_node_id(call_id) {
		return none
	}
	call := tc.a.node(call_id)
	if call.kind != .call || call.children_count == 0 {
		return none
	}
	callee := tc.a.child_node(call, 0)
	mut buffer_id := flat.NodeId(-1)
	if callee.kind == .selector && callee.children_count == 1
		&& callee.value in ['vstring', 'vstring_with_len'] {
		// The local must hold a `&u8`, `&char` or `voidptr` allocation, so this is the
		// builtin method. Local types are not resolved during the prescan.
		buffer_id = tc.a.child(callee, 0)
	} else if callee.kind == .ident && call.children_count > 1
		&& callee.value in ['tos', 'tos2', 'tos3', 'tos4', 'tos5'] {
		if !tc.ownership_call_is_builtin(call_id, callee.value) {
			return none
		}
		buffer_id = tc.a.child(call, 1)
	} else {
		return none
	}
	if !tc.valid_node_id(buffer_id) {
		return none
	}
	buffer := tc.a.node(buffer_id)
	if buffer.kind != .ident || buffer.value.len == 0 {
		return none
	}
	return buffer_id
}

// ownership_buffer_uses_are_local checks every mention of `name` below `id` against an
// allow-list of uses that cannot keep the pointer: a declaration or assignment of a new
// allocation (counted in `decls`), a reallocation of itself, an element access `name[i]`,
// pointer arithmetic passed to the builtin memory copy and fill functions, and the
// string constructor of a `return`. Any other mention, including a different binding of
// the same name or a closure capture, may alias the buffer. `stmt` is set when the value
// of `id` is discarded: copy and fill calls return their destination, so they are only
// accepted as statements.
fn (tc &TypeChecker) ownership_buffer_uses_are_local(id flat.NodeId, name string, stmt bool, mut decls int) bool {
	if !tc.valid_node_id(id) {
		return true
	}
	node := tc.a.node(id)
	match node.kind {
		.ident, .param {
			return node.value != name
		}
		.decl_assign, .assign {
			if node.children_count == 2 && tc.ownership_expr_names_local(tc.a.child(node, 0), name) {
				if node.kind == .assign && node.op != .assign {
					return false
				}
				rhs_id := tc.a.child(node, 1)
				if node.kind == .decl_assign {
					decls++
				}
				return tc.ownership_buffer_allocation_is_local(rhs_id, name, mut decls)
			}
		}
		.index {
			// `name[i]` reads or writes one byte. `&name[i]` is a prefix, rejected below.
			if node.children_count == 2 && tc.ownership_expr_names_local(tc.a.child(node, 0), name) {
				index_id := tc.a.child(node, 1)
				if tc.valid_node_id(index_id) && tc.a.node(index_id).kind == .range {
					return false
				}
				return tc.ownership_buffer_uses_are_local(index_id, name, false, mut decls)
			}
		}
		.prefix {
			if node.op == .amp && node.children_count == 1
				&& tc.ownership_expr_mentions_name(tc.a.child(node, 0), name) {
				return false
			}
		}
		.call {
			if returns_pointer := tc.ownership_call_buffer_memory_op(id) {
				if returns_pointer && !stmt {
					return false
				}
				for i in 1 .. node.children_count {
					arg_id := tc.a.child(node, i)
					if !tc.ownership_buffer_pointer_operand(arg_id, name, mut decls)
						&& !tc.ownership_buffer_uses_are_local(arg_id, name, false, mut decls) {
						return false
					}
				}
				return true
			}
		}
		.return_stmt {
			if node.children_count == 1 {
				expr_id := tc.a.child(node, 0)
				if buffer_id := tc.ownership_buffer_string_source(expr_id) {
					if tc.a.node(buffer_id).value == name {
						return tc.ownership_buffer_uses_except(tc.ownership_unwrap_unsafe_value(expr_id),
							buffer_id, name, mut decls)
					}
				}
			}
		}
		else {}
	}
	for i in 0 .. node.children_count {
		child_stmt := tc.ownership_buffer_child_is_stmt(node, i, stmt)
		if !tc.ownership_buffer_uses_are_local(tc.a.child(node, i), name, child_stmt, mut decls) {
			return false
		}
	}
	return true
}

// ownership_buffer_child_is_stmt reports whether child `i` of `node` is a statement whose
// value is discarded. The last statement of a block or branch is the value of that block
// when the block itself is used as a value, as in `x := unsafe { vmemset(buf, 0, n) }`.
fn (tc &TypeChecker) ownership_buffer_child_is_stmt(node flat.Node, i int, stmt bool) bool {
	last := i == int(node.children_count) - 1
	match node.kind {
		.block {
			return !last || stmt
		}
		.expr_stmt {
			return stmt
		}
		.if_expr, .match_stmt {
			// The condition or subject is a value; the branches discard theirs as the
			// whole expression does.
			return i > 0 && stmt
		}
		.for_stmt {
			return i >= 3
		}
		.for_in_stmt {
			return i >= node.value.int()
		}
		.match_branch {
			body_start := if node.value == 'else' { 0 } else { node.value.int() }
			return i >= body_start && (!last || stmt)
		}
		else {
			return false
		}
	}
}

// ownership_buffer_uses_except checks the subtree `id` while allowing the node `allowed`.
fn (tc &TypeChecker) ownership_buffer_uses_except(id flat.NodeId, allowed flat.NodeId, name string, mut decls int) bool {
	if id == allowed || !tc.valid_node_id(id) {
		return true
	}
	node := tc.a.node(id)
	if node.kind in [.ident, .param] {
		return node.value != name
	}
	for i in 0 .. node.children_count {
		if !tc.ownership_buffer_uses_except(tc.a.child(node, i), allowed, name, mut decls) {
			return false
		}
	}
	return true
}

// ownership_buffer_pointer_operand reports whether `id` is `name`, a pointer cast of it,
// or `name + offset`/`name - offset` whose offset does not mention the buffer.
fn (tc &TypeChecker) ownership_buffer_pointer_operand(id flat.NodeId, name string, mut decls int) bool {
	mut cur := tc.ownership_unwrap_unsafe_value(id)
	for tc.valid_node_id(cur) && tc.a.node(cur).kind == .cast_expr
		&& tc.a.node(cur).children_count == 1 {
		cur = tc.ownership_unwrap_unsafe_value(tc.a.child(tc.a.node(cur), 0))
	}
	if !tc.valid_node_id(cur) {
		return false
	}
	node := tc.a.node(cur)
	if node.kind == .ident {
		return node.value == name
	}
	if node.kind == .infix && node.op in [.plus, .minus] && node.children_count == 2 {
		return tc.ownership_buffer_pointer_operand(tc.a.child(node, 0), name, mut decls)
			&& !tc.ownership_expr_mentions_name(tc.a.child(node, 1), name)
	}
	return false
}

// ownership_call_buffer_memory_op recognizes builtin copy, fill and compare calls, which
// read or write the bytes of their pointer arguments without keeping them. The result
// reports whether the call returns its destination pointer.
fn (tc &TypeChecker) ownership_call_buffer_memory_op(call_id flat.NodeId) ?bool {
	call := tc.a.node(call_id)
	if call.children_count == 0 {
		return none
	}
	callee := tc.a.child_node(call, 0)
	if callee.kind == .ident && callee.value in ['vmemcpy', 'vmemmove', 'vmemset', 'vmemcmp']
		&& tc.ownership_call_is_builtin(call_id, callee.value) {
		return callee.value != 'vmemcmp'
	}
	if callee.kind == .selector && callee.children_count == 1
		&& callee.value in ['memcpy', 'memmove', 'memset', 'memcmp'] {
		base := tc.a.child_node(callee, 0)
		if base.kind == .ident && base.value == 'C' {
			return callee.value != 'memcmp'
		}
	}
	return none
}

fn (tc &TypeChecker) ownership_call_is_builtin(call_id flat.NodeId, name string) bool {
	// A module may declare its own function with a builtin name.
	resolved := tc.resolved_call_name(call_id) or { name }
	return resolved in [name, 'builtin.${name}'] && tc.ownership_fn_declared_in_builtin(name)
}

fn (tc &TypeChecker) ownership_expr_names_local(id flat.NodeId, name string) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.node(clean_id)
	return node.kind == .ident && node.value == name
}

fn (tc &TypeChecker) ownership_expr_mentions_name(id flat.NodeId, name string) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind in [.ident, .param] && node.value == name {
		return true
	}
	for i in 0 .. node.children_count {
		if tc.ownership_expr_mentions_name(tc.a.child(node, i), name) {
			return true
		}
	}
	return false
}

// ownership_buffer_allocation_is_local reports whether `id` stores a new builtin allocation,
// or reallocates `name` itself, and whether its arguments keep the buffer local.
fn (tc &TypeChecker) ownership_buffer_allocation_is_local(id flat.NodeId, name string, mut decls int) bool {
	mut call_id := tc.ownership_unwrap_unsafe_value(id)
	for tc.valid_node_id(call_id) && tc.a.node(call_id).kind == .cast_expr
		&& tc.a.node(call_id).children_count == 1 {
		// `&u8(malloc(n))` keeps a character buffer; another pointer type can have
		// its own `vstring` method.
		cast := tc.a.node(call_id)
		if pointer_builtin_receiver_type_id(tc.parse_type(cast.source_value_id())) == 0 {
			return false
		}
		call_id = tc.ownership_unwrap_unsafe_value(tc.a.child(cast, 0))
	}
	if !tc.valid_node_id(call_id) {
		return false
	}
	call := tc.a.node(call_id)
	if call.kind != .call || call.children_count < 2 {
		return false
	}
	callee := tc.a.child_node(call, 0)
	if callee.kind != .ident {
		return false
	}
	mut first_arg := 1
	if callee.value in ['v_realloc', 'realloc_data'] {
		if !tc.ownership_expr_names_local(tc.a.child(call, 1), name) {
			return false
		}
		first_arg = 2
	} else if callee.value !in ['malloc', 'malloc_noscan', 'malloc_uninit', 'malloc_string_buffer',
		'vcalloc', 'vcalloc_noscan'] {
		return false
	}
	if !tc.ownership_call_is_builtin(call_id, callee.value) {
		return false
	}
	for i in first_arg .. call.children_count {
		if !tc.ownership_buffer_uses_are_local(tc.a.child(call, i), name, false, mut decls) {
			return false
		}
	}
	return true
}

// ownership_unwrap_unsafe_value looks through parentheses and `unsafe { expr }` blocks.
fn (tc &TypeChecker) ownership_unwrap_unsafe_value(id flat.NodeId) flat.NodeId {
	mut cur := tc.ownership_unwrap_expr(id)
	for tc.valid_node_id(cur) {
		node := tc.a.node(cur)
		if node.kind != .block || node.value != 'unsafe' || node.children_count != 1 {
			break
		}
		cur = tc.ownership_unwrap_expr(tc.a.child(node, 0))
	}
	return cur
}

fn (mut tc TypeChecker) ownership_expr_is_fresh_string(id flat.NodeId) bool {
	return tc.ownership_expr_is_fresh_string_in(id, false, map[string]Type{})
}

// ownership_expr_is_fresh_string_in accepts more calls while option_strings_owned is set. With
// wrapped_ok, a call that returns `?string` or `!string` counts: a function with that return
// type that returns the call passes the call's result on. A call without a type yet counts by
// the declared return type of its callee. local_types gives the types of parameters, which a
// prescan knows before the body is checked. Outside of option_strings_owned these calls prove
// nothing, so that callers only own such a result when every use of it is known to be safe.
fn (mut tc TypeChecker) ownership_expr_is_fresh_string_in(id flat.NodeId, wrapped_ok bool, local_types map[string]Type) bool {
	owns_options := tc.ownership_state().option_strings_owned
	mut cur := id
	for tc.valid_node_id(cur) {
		node := tc.a.node(cur)
		match node.kind {
			.paren {
				if node.children_count == 0 {
					return false
				}
				cur = tc.a.child(node, 0)
			}
			.string_literal {
				return true
			}
			.string_interp {
				return tc.ownership_string_interp_allocates(cur)
			}
			.infix {
				// The builtin concatenation always allocates. An overloaded `+` of a string
				// alias, which can return an operand, has the alias as its result type.
				return node.op == .plus && node.children_count == 2
					&& tc.resolve_type(cur) is String
			}
			.call {
				call_type := tc.resolve_type(cur)
				if call_type !is String && !(owns_options && (call_type is Unknown
					|| (wrapped_ok && tc.ownership_return_type_carries_string(call_type)))) {
					return false
				}
				// Resolving the callee records the dependency that rescans this function
				// once the callee's summary changes.
				// A method of a local or a parameter (`e.id()`) resolves through the
				// type of its receiver.
				mut recv_types := if owns_options { local_types.clone() } else { map[string]Type{} }
				callee := tc.a.child_node(node, 0)
				if callee.kind == .selector && callee.children_count > 0 {
					recv := tc.a.child_node(callee, 0)
					if recv.kind == .ident {
						recv_type := tc.resolve_type(tc.a.child(callee, 0))
						recv_types[recv.value] = if owns_options && recv_type is Unknown {
							local_types[recv.value] or { recv_type }
						} else {
							recv_type
						}
					}
				}
				if info := tc.ownership_prescan_call_info(*node, recv_types) {
					// Before the body is checked, a method call on a parameter has no
					// type yet, so the callee's return type decides.
					if call_type is Unknown && unalias_type(info.return_type) !is String
						&& !(wrapped_ok && tc.ownership_return_type_carries_string(info.return_type)) {
						return false
					}
					st := tc.ownership_state()
					if tc.ownership_fn_returns_fresh_string(info.name) || (info.name != ''
						&& info.name == st.fresh_string_prescan_fn) {
						// A callback parameter hides the function with its name.
						return callee.kind != .ident || st.fresh_string_prescan_fn == ''
							|| callee.value in st.ownership_fn_value_vars
							|| !tc.ownership_node_binds_name(st.fresh_string_prescan_node, callee.value)
					}
				}
				if call_type is Unknown {
					return false
				}
				return tc.ownership_prescan_builtin_fresh_string_call(*node, map[string]Type{})
					|| tc.ownership_expr_creates_owned_value(cur)
			}
			else {
				return false
			}
		}
	}
	return false
}

fn (mut tc TypeChecker) ownership_prescan_fresh_array_element(id flat.NodeId, local_types map[string]Type) bool {
	node := tc.a.node(tc.ownership_unwrap_expr(id))
	if node.kind == .array_init {
		typ := unalias_type(tc.resolve_type(id))
		if typ !is Array { return false }
		element_has_storage := tc.ownership_type_requires_destruction(typ.elem_type)
		mut has_init := false
		for i in 0 .. node.children_count {
			field := tc.a.child_node(node, i)
			if field.kind != .field_init || field.children_count != 1 {
				return false
			}
			if field.value in ['len', 'cap'] { continue }
			if field.value != 'init' { return false }
			has_init = true
			if element_has_storage
				&& !tc.ownership_prescan_fresh_array_element(tc.a.child(field, 0), local_types) {
				return false
			}
		}
		// Scalar elements cannot retain another allocation. Resource-bearing
		// defaults need their own proof; an explicit initializer is checked above.
		return has_init || !element_has_storage
	}
	if node.kind == .array_literal {
		for i in 0 .. node.children_count {
			elem_id := tc.a.child(node, i)
			elem := tc.a.node(tc.ownership_unwrap_expr(elem_id))
			// A local or a parameter is moved into the literal, or cloned by it when its
			// owner keeps it (see ownership_consume_array_literal_element), so the
			// literal owns its copy alone. A global is stored without a clone, and a
			// resource that has no clone of its own is shared by `[r, r]`.
			if elem.kind == .ident && elem.value.len > 0
				&& !tc.ownership_prescan_reads_global(tc.ownership_unwrap_expr(elem_id), elem.value) {
				elem_type := local_types[elem.value] or { tc.resolve_type(elem_id) }
				if elem_type !is Unknown && tc.ownership_type_requires_destruction(elem_type) {
					mut seen := map[u64]bool{}
					if tc.ownership_default_clone_missing_method_inner(elem_type, true, mut seen) == none {
						continue
					}
					return false
				}
			}
			if !tc.ownership_prescan_fresh_array_element(elem_id, local_types) {
				return false
			}
		}
		return true
	}
	if node.kind == .string_literal {
		return true
	}
	if node.kind == .string_interp {
		return tc.ownership_string_interp_allocates(tc.ownership_unwrap_expr(id))
	}
	if node.kind == .infix && node.op == .plus
		&& tc.ownership_prescan_is_string(tc.ownership_unwrap_expr(id), local_types) {
		// A concatenation allocates a new string.
		return true
	}
	if node.kind == .assoc && node.children_count > 0 {
		// `T{...base, f: v}` copies a field or an element of another value with its
		// own fields cloned, because the owner of the base still frees it. The
		// fields that it sets must be new too.
		if !tc.ownership_prescan_is_projection(tc.a.child(node, 0), local_types) {
			return false
		}
		for i in 1 .. node.children_count {
			field := tc.a.child_node(node, i)
			if field.kind != .field_init || field.children_count != 1
				|| !tc.ownership_prescan_fresh_array_element(tc.a.child(field, 0), local_types) {
				return false
			}
		}
		return true
	}
	if node.kind == .struct_init && unalias_type(tc.resolve_type(id)) is Struct {
		// A struct literal is new storage when every field value it sets is.
		for i in 0 .. node.children_count {
			mut value_id := tc.a.child(node, i)
			field := tc.a.node(value_id)
			if field.kind == .field_init {
				if field.children_count != 1 {
					return false
				}
				value_id = tc.a.child(field, 0)
			}
			if !tc.ownership_prescan_fresh_array_element(value_id, local_types) {
				return false
			}
		}
		return true
	}
	if node.kind == .or_expr && node.children_count > 0 {
		// `f()!`, `f()?` and `f() or { continue }` give the value of the call or leave.
		if node.value in ['!', '?']
			|| (node.children_count == 2 && tc.ownership_prescan_block_leaves(tc.a.child(node, 1))) {
			return tc.ownership_prescan_fresh_array_element(tc.a.child(node, 0), local_types)
		}
		return false
	}
	if node.kind == .call {
		if tc.ownership_prescan_builtin_fresh_string_call(*node, local_types) {
			return true
		}
		// A call that returns a new value, such as the `.str()` of a number or a
		// function whose every return is a new string or an owned value built from
		// none of its arguments.
		if info := tc.ownership_prescan_call_info(*node, local_types) {
			if tc.ownership_builtin_fresh_copy_call_name(info.name)
				|| tc.ownership_state().fresh_string_returns[info.name]
				|| tc.ownership_fn_returns_fresh_owned(info.name) {
				return true
			}
		}
	}
	// A field of a local (`o.typ`) is typed from the local, because the scopes of
	// the parameters do not exist yet.
	typ := local_types[tc.ownership_expr_ident_name(id)] or {
		tc.ownership_prescan_field_chain_type(tc.ownership_unwrap_expr(id), local_types) or {
			tc.resolve_type(id)
		}
	}
	return typ !is Unknown && !tc.ownership_type_requires_destruction(typ)
}

// ownership_prescan_block_leaves reports an `or` block that ends with `continue`, `break` or
// `return`, so it gives no value of its own.
fn (tc &TypeChecker) ownership_prescan_block_leaves(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	block := tc.a.node(id)
	if block.kind != .block || block.children_count == 0 {
		return false
	}
	mut last := tc.a.child_node(block, block.children_count - 1)
	if last.kind == .expr_stmt && last.children_count == 1 {
		last = tc.a.child_node(last, 0)
	}
	return last.kind in [.continue_stmt, .break_stmt, .return_stmt]
}

// ownership_prescan_reads_global reports whether the identifier `id` with the name `name`
// reads a global. The scopes do not exist yet during the prescan, so a local, a parameter
// or a loop value that shadows the global is looked up in the blocks around `id`.
fn (tc &TypeChecker) ownership_prescan_reads_global(id flat.NodeId, name string) bool {
	if name !in tc.global_names {
		return false
	}
	mut current := id
	for {
		parent_id := tc.direct_parent_id(current)
		if !tc.valid_node_id(parent_id) || parent_id == current {
			return true
		}
		parent := tc.a.node(parent_id)
		for i in 0 .. parent.children_count {
			child_id := tc.a.child(parent, i)
			if child_id == current {
				break
			}
			if !tc.valid_node_id(child_id) {
				continue
			}
			child := tc.a.node(child_id)
			if child.value == name && (child.kind == .param
				|| (child.kind == .ident && parent.kind == .for_in_stmt && i < 2)) {
				return false
			}
			if child.kind == .decl_assign {
				for lhs_id in tc.multi_assign_lhs_ids(*child) {
					if tc.ownership_expr_names_local(lhs_id, name) {
						return false
					}
				}
			}
		}
		if parent.kind in [.fn_decl, .fn_literal, .lambda_expr] {
			return true
		}
		current = parent_id
	}
	return true
}

// ownership_prescan_is_projection reports a field or an array element of a named value, such
// as `t.cols[i]` or `p.name`. An append or a struct update copies it with its own fields cloned,
// or moves it out of a local, so the copy has one owner. A map read is not one: the value it
// reads is not addressable and keeps the map's storage.
fn (mut tc TypeChecker) ownership_prescan_is_projection(id flat.NodeId, local_types map[string]Type) bool {
	mut cur := tc.ownership_unwrap_expr(id)
	mut projected := false
	for tc.valid_node_id(cur) {
		node := tc.a.node(cur)
		if node.kind == .ident {
			return projected && node.value.len > 0
		}
		if node.kind !in [.selector, .index] || node.children_count == 0 {
			return false
		}
		if node.kind == .index {
			if node.value == 'range' {
				return false
			}
			container := tc.ownership_prescan_projection_type(tc.a.child(node, 0), local_types) or {
				return false
			}
			if unalias_type(unwrap_pointer(container)) !is Array {
				return false
			}
		}
		projected = true
		cur = tc.ownership_unwrap_expr(tc.a.child(node, 0))
	}
	return false
}

// ownership_prescan_projection_type is the type of a named value, or of a field or an array
// element of one, read while the body is not checked yet.
fn (mut tc TypeChecker) ownership_prescan_projection_type(id flat.NodeId, local_types map[string]Type) ?Type {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return none
	}
	resolved := tc.resolve_type(clean_id)
	if resolved !is Unknown {
		return resolved
	}
	node := tc.a.node(clean_id)
	if node.kind == .ident {
		return local_types[node.value] or { return none }
	}
	if node.children_count == 0 {
		return none
	}
	base := unalias_type(unwrap_all_pointers(tc.ownership_prescan_projection_type(tc.a.child(node,
		0), local_types)?))
	if node.kind == .selector && base is Struct {
		return tc.struct_field_type(base.source_type_id(), node.value)
	}
	if node.kind == .index && node.value != 'range' && base is Array {
		return base.elem_type
	}
	return none
}

// ownership_prescan_builtin_fresh_string_call reports a call of a builtin string method that
// returns a new allocation. Prescanning precedes the checks that record call results.
fn (mut tc TypeChecker) ownership_prescan_builtin_fresh_string_call(node flat.Node, local_types map[string]Type) bool {
	return tc.ownership_prescan_builtin_string_method_call(node, local_types, ['clone', 'to_owned',
		'str', 'repeat', 'to_upper', 'to_lower', 'to_upper_ascii', 'to_lower_ascii'])
}

// ownership_prescan_builtin_bytes_call reports a call of the builtin `string.bytes`, which
// copies the receiver into a new array.
fn (mut tc TypeChecker) ownership_prescan_builtin_bytes_call(node flat.Node, local_types map[string]Type) bool {
	return tc.ownership_prescan_builtin_string_method_call(node, local_types, ['bytes'])
}

// ownership_prescan_builtin_string_method_call reports a call of one of the builtin `string`
// `methods`, resolving the receiver from the prescanned local types when the call is unresolved.
fn (mut tc TypeChecker) ownership_prescan_builtin_string_method_call(node flat.Node, local_types map[string]Type, methods []string) bool {
	if info := tc.ownership_prescan_call_info(node, local_types) {
		if !info.name.starts_with('string.') {
			return false
		}
		for method in methods {
			if info.name.len == 'string.'.len + method.len && info.name.ends_with(method) {
				return tc.ownership_fn_declared_in_builtin(info.name)
			}
		}
		return false
	}
	if node.children_count == 0 {
		return false
	}
	callee := tc.a.child_node(&node, 0)
	if callee.kind != .selector || callee.children_count == 0 || callee.value !in methods {
		return false
	}
	recv_id := tc.a.child(callee, 0)
	recv_type := local_types[tc.ownership_expr_ident_name(recv_id)] or {
		tc.ownership_prescan_field_chain_type(recv_id, local_types) or { tc.resolve_type(recv_id) }
	}
	return unalias_type(recv_type) is String
		&& tc.ownership_fn_declared_in_builtin('string.${callee.value}')
}

// ownership_prescan_is_string reports a value proven to have exactly the builtin type `string`.
// A concatenation has it when both operands do. One operand is not enough: the other one can be
// an alias of `string` with its own `+`, which may return an operand instead of new storage. An
// operand of an alias, generic or unknown type is not proven, so its concatenation stays unfreed.
fn (mut tc TypeChecker) ownership_prescan_is_string(id flat.NodeId, local_types map[string]Type) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.node(clean_id)
	match node.kind {
		.string_literal, .string_interp {
			return true
		}
		.infix {
			return node.op == .plus && node.children_count == 2
				&& tc.ownership_prescan_is_string(tc.a.child(node, 0), local_types)
				&& tc.ownership_prescan_is_string(tc.a.child(node, 1), local_types)
		}
		.call {
			if node.children_count == 0 {
				return false
			}
			callee := tc.a.child_node(node, 0)
			if callee.kind == .ident && callee.value in local_types {
				// A local function value can hide a function with the same name.
				return false
			}
			if info := tc.ownership_prescan_call_info(*node, local_types) {
				return info.return_type is String
			}
			// The receiver must be a `string` too: an alias can declare a method with the
			// name of a builtin one.
			return callee.kind == .selector && callee.children_count > 0
				&& tc.ownership_prescan_is_string(tc.a.child(callee, 0), local_types)
				&& tc.ownership_prescan_builtin_fresh_string_call(*node, local_types)
		}
		.ident, .selector, .index {
			if typ := tc.ownership_prescan_field_chain_type(clean_id, local_types) {
				return typ is String
			}
			if node.kind == .index {
				return false
			}
			typ := local_types[tc.ownership_expr_ident_name(clean_id)] or {
				tc.resolve_type(clean_id)
			}
			return typ is String
		}
		.cast_expr {
			return tc.resolve_type(clean_id) is String
		}
		else {
			return false
		}
	}
}

// Only direct parameter-header returns guarantee that a synthetic slice argument
// is acquired on every path. Any other return keeps conservative source loans.
fn (mut tc TypeChecker) ownership_return_node_uses_only_array_param_headers(node flat.Node, fn_name string, param_names []string, local_types map[string]Type) bool {
	if node.kind in [.fn_literal, .lambda_expr, .defer_stmt] {
		return true
	}
	if node.kind == .return_stmt {
		for i in 0 .. node.children_count {
			expr_id := tc.ownership_unwrap_expr(tc.a.child(&node, i))
			expr := tc.a.node(expr_id)
			if expr.kind != .prefix || expr.op != .amp || expr.children_count != 1 {
				return false
			}
			child := tc.a.node(tc.ownership_unwrap_expr(tc.a.child(expr, 0)))
			if child.kind != .ident || child.value !in param_names {
				return false
			}
			param_idx := param_names.index(child.value)
			param_type := local_types[child.value] or { return false }
			if !tc.ownership_call_param_is_mut(fn_name, param_idx)
				|| unalias_type(unwrap_pointer(param_type)) !is Array {
				return false
			}
		}
		return true
	}
	for i in 0 .. node.children_count {
		if !tc.ownership_return_node_uses_only_array_param_headers(*tc.a.child_node(&node, i), fn_name, param_names, local_types) {
			return false
		}
	}
	return true
}

fn (mut tc TypeChecker) ownership_prescan_returned_fn_literal(fn_name string, id flat.NodeId, node flat.Node) {
	literal_name := ownership_fn_literal_name(fn_name, id)
	if tc.ownership_return_record_calls && tc.ownership_return_current_item >= 0 {
		tc.ownership_return_item_by_name[literal_name] = tc.ownership_return_current_item
	}
	tc.ownership_register_fn_literal_signature(literal_name, node)
	before := tc.ownership_return_prescan_fn_state_count(literal_name)
	tc.ownership_prescan_fn_return_node(literal_name, node, tc.ownership_sum_prescan_needed())
	if tc.ownership_return_prescan_fn_state_count(literal_name) != before {
		tc.ownership_return_item_changed = true
	}
}

fn (tc &TypeChecker) ownership_fn_name(node flat.Node) string {
	return tc.qualify_fn_name(node.value)
}

// A clone can duplicate owned fields while retaining pointers in plain-data
// fields. Only erase parameter provenance when every field becomes independent.
fn (tc &TypeChecker) ownership_copy_has_independent_storage(typ Type, mut seen map[u32]bool) bool {
	clean := unalias_type(typ)
	match clean {
		// A copy of a function value shares only code, which no drop frees.
		String, Primitive, Char, Rune, ISize, USize, Enum, FnType { return true }
		Array {
			return tc.ownership_copy_has_independent_storage(clean.elem_type, mut seen)
		}
		ArrayFixed {
			return tc.ownership_copy_has_independent_storage(clean.elem_type, mut seen)
		}
		Map {
			return tc.ownership_copy_has_independent_storage(clean.key_type, mut seen)
				&& tc.ownership_copy_has_independent_storage(clean.value_type, mut seen)
		}
		Struct {
			name := clean.source_type_id()
			if flat.source_type_query(name).has(.c_prefix) || name in tc.unions
				|| tc.type_text_has_generic_placeholder(name) {
				return false
			}
			if seen[name] { return true }
			seen[name] = true
			for field in tc.struct_fields_for_type(name) {
				// A plain pointer field is copied by value: the clone keeps the
				// same pointee, which the struct destructor does not release.
				if unalias_type(field.typ) is Pointer { continue }
				if tc.struct_field_is_shared(name, field.name)
					|| !tc.ownership_copy_has_independent_storage(field.typ, mut seen) {
					return false
				}
			}
			return true
		}
		SumType {
			// The copy clones the variant (see the default clone of a sum type),
			// so it is independent when each variant is.
			name_id := clean.source_type_id()
			if seen[name_id] { return true }
			seen[name_id] = true
			if tc.sum_escape_has_pointer_variant(clean) { return false }
			base_name := tc.sum_base_name(name_id)
			variants := tc.sum_types.type_ids(base_name) or { return false }
			for variant in variants {
				concrete := tc.parse_type(tc.concrete_sum_variant_name(name_id, variant))
				if unalias_type(concrete) is Pointer
					|| !tc.ownership_copy_has_independent_storage(concrete, mut seen) {
					return false
				}
			}
			return true
		}
		else { return false }
	}
}

// ownership_autofree_returns_param_variant_copy reports `return e` of a by-value
// sum or interface parameter `e` that a smartcast narrows to a variant, such as
// `if e is Leaf { return e }`. Autofree returns a copy of the variant, so the
// caller owns the result and does not borrow the argument.
fn (tc &TypeChecker) ownership_autofree_returns_param_variant_copy(fn_name string, param_idx int, id flat.NodeId, param_type Type) bool {
	declared := unalias_type(param_type)
	if !tc.autofree_mode || (declared !is SumType && declared !is Interface) { return false }
	variant := tc.resolve_type(id)
	// The return copies the variant even when the copy shares storage through a
	// pointer, so a copy in the caller would share the same storage.
	return !semantic_types_equal(declared, unalias_type(variant))
		&& tc.ownership_autofree_copies_parameter(fn_name, param_idx, id, variant)
}

// Match the independent copy inserted when a by-value parameter is stored in an
// aggregate (see ownership_clone_autofree_aggregate_alias). Strings acquire their own
// buffer. A type with an explicit destructor is copied only when it also has a clone.
pub fn (tc &TypeChecker) ownership_autofree_copies_parameter_storage(fn_name string, param_idx int, id flat.NodeId, typ Type) bool {
	mut seen := map[u32]bool{}
	return tc.ownership_copy_has_independent_storage(typ, mut seen)
		&& tc.ownership_autofree_copies_parameter(fn_name, param_idx, id, typ)
}

// ownership_autofree_copies_parameter reports a by-value parameter that autofree
// copies when a literal stores it or a return gives it. The copy can still share
// storage through a pointer (see ownership_copy_has_independent_storage).
fn (tc &TypeChecker) ownership_autofree_copies_parameter(fn_name string, param_idx int, id flat.NodeId, typ Type) bool {
	if !tc.autofree_mode || unalias_type(typ) is Pointer
		|| !tc.ownership_type_requires_destruction(typ)
		|| (typ !is String && tc.ownership_drop_target_for_type_name(typ.source_type_id()) != none
			&& !tc.ownership_custom_drops_have_clone(typ))
		|| tc.ownership_borrowed_copy_missing_clone(id, typ) != none {
		return false
	}
	if literal := tc.ownership_fn_literal_node(fn_name) {
		// A fn literal has no separate declaration: its parameters belong to the
		// literal node, and its body already runs inside the enclosing function's
		// cleanup policy.
		if tc.ownership_cur_fn_is_manualfree() {
			return false
		}
		mut idx := 0
		for i in 0 .. literal.children_count {
			param := tc.child_of_kind(literal, i, .param) or { break }
			if idx == param_idx {
				return !param.is_mut && param.op != .amp
			}
			idx++
		}
		return false
	}
	decl := tc.visible_mutation_fn_decl(fn_name, tc.cur_module) or { return false }
	fn_node := tc.a.node(flat.NodeId(decl.idx))
	if fn_node.skip_ownership_drops()
		|| tc.declaration_has_attribute(flat.NodeId(decl.idx), 'manualfree')
		|| tc.ownership_fn_keeps_value_semantics(*fn_node) {
		return false
	}
	if param_idx == 0 && tc.ownership_own_clone_receiver(decl.idx, typ) != ''
		&& !tc.ownership_own_clone_copies_fields(typ) {
		return false
	}
	param := tc.visible_mutation_fn_param(decl, param_idx) or { return false }
	return !param.is_mut && param.op != .amp
		&& !tc.ownership_subtree_rebinds_parameter(flat.NodeId(decl.idx), param.value)
}

// The return prescan identifies parameters by name. Keep its copy proof
// conservative when a local declaration can shadow that name.
fn (tc &TypeChecker) ownership_subtree_rebinds_parameter(id flat.NodeId, name string) bool {
	if !tc.valid_node_id(id) { return false }
	node := tc.a.node(id)
	if node.kind in [.fn_literal, .lambda_expr] { return false }
	if node.kind == .decl_assign {
		for lhs_id in tc.multi_assign_lhs_ids(*node) {
			lhs := tc.a.node(lhs_id)
			if lhs.kind == .ident && lhs.value == name { return true }
		}
	} else if node.kind == .for_in_stmt {
		for i in 0 .. int_min(2, node.children_count) {
			binding := tc.a.child_node(node, i)
			if binding.kind == .ident && binding.value == name { return true }
		}
	} else if node.kind == .select_branch && node.value == 'recv' && node.children_count > 0 {
		binding := tc.a.child_node(node, 0)
		if binding.kind == .ident && binding.value == name { return true }
	} else if node.kind == .comptime_for && comptime_for_declares_var_in_value(node.value, name) {
		return true
	}
	for i in 0 .. node.children_count {
		if tc.ownership_subtree_rebinds_parameter(tc.a.child(node, i), name) { return true }
	}
	return false
}

// A direct array field returned from a by-value receiver is cloned during
// body checking. Record its owner before parallel callers are checked.
fn (tc &TypeChecker) ownership_copies_receiver_array_field(fn_name string, id flat.NodeId, node flat.Node, local_types map[string]Type) bool {
	if !tc.autofree_mode || node.kind != .selector || node.children_count != 1 { return false }
	result := tc.fn_ret_types[fn_name] or { return false }
	// An alias of an array (type Columns = []Column) is an array too.
	if unalias_type(result) !is Array { return false }
	base := tc.a.child_node(&node, 0)
	if base.kind != .ident { return false }
	typ := local_types[base.value] or { return false }
	// An immutable pointer receiver (`fn (o &T) f() []U { return o.f }`) is also
	// copied by the lowering, because the caller keeps the receiver.
	struct_type := if typ is Pointer { unalias_type(typ.base_type) } else { typ }
	if struct_type !is Struct { return false }
	field := tc.struct_field_type(struct_type.source_type_id(), node.value) or { return false }
	if !semantic_types_equal(field, result)
		&& !semantic_types_equal(unalias_type(field), unalias_type(result)) {
		return false
	}
	decl := tc.visible_mutation_fn_decl(fn_name, tc.cur_module) or { return false }
	if !tc.a.node(flat.NodeId(decl.idx)).value.contains('.') { return false }
	receiver := tc.visible_mutation_fn_param(decl, 0) or { return false }
	if base.value != receiver.value { return false }
	if typ is Pointer {
		return !receiver.is_mut && tc.ownership_autofree_copies_pointer_receiver_field(fn_name,
			id, field)
	}
	if tc.ownership_autofree_copies_parameter_storage(fn_name, 0, id, field) {
		return true
	}
	return !receiver.is_mut && receiver.op != .amp
		&& !tc.ownership_subtree_rebinds_parameter(flat.NodeId(decl.idx), receiver.value)
		&& tc.ownership_autofree_copies_pointer_receiver_field(fn_name, id, field)
}

// ownership_type_reaches_reference reports whether a value of `typ` holds a reference, such
// as a `&T` or `?&T` field, a shared field, or a C or union type, directly or through its
// value fields, arrays and options. A handwritten free() can release what a reference points
// to, which a copy shares with its source.
fn (tc &TypeChecker) ownership_type_reaches_reference(typ Type, mut seen map[u32]bool) bool {
	clean := unalias_type(typ)
	match clean {
		Pointer {
			return true
		}
		Array {
			return tc.ownership_type_reaches_reference(clean.elem_type, mut seen)
		}
		ArrayFixed {
			return tc.ownership_type_reaches_reference(clean.elem_type, mut seen)
		}
		Map {
			return tc.ownership_type_reaches_reference(clean.key_type, mut seen)
				|| tc.ownership_type_reaches_reference(clean.value_type, mut seen)
		}
		OptionType {
			return tc.ownership_type_reaches_reference(clean.base_type, mut seen)
		}
		ResultType {
			return tc.ownership_type_reaches_reference(clean.base_type, mut seen)
		}
		Struct {
			name := clean.source_type_id()
			if flat.source_type_query(name).has(.c_prefix) || name in tc.unions
				|| tc.type_text_has_generic_placeholder(name) {
				return true
			}
			if seen[name] {
				return false
			}
			seen[name] = true
			for field in tc.struct_fields_for_type(name) {
				if tc.struct_field_is_shared(name, field.name)
					|| tc.ownership_type_reaches_reference(field.typ, mut seen) {
					return true
				}
			}
			return false
		}
		String, Primitive, Char, Rune, Enum {
			return false
		}
		else {
			return true
		}
	}
}

// ownership_explicit_drop_frees_own_fields reports whether every handwritten free() of the
// struct `typ` only calls `.free()` on value fields of its receiver, each of which releases
// only its own storage. A free() that does anything else, such as releasing a resource
// found through an id or a file descriptor, can release what a copy shares with its source.
// A type with a drop() method, or with no free() declaration found, is never accepted.
fn (tc &TypeChecker) ownership_explicit_drop_frees_own_fields(typ Struct, mut seen map[u32]bool) bool {
	name := typ.source_type_id()
	if seen[name] {
		return true
	}
	seen[name] = true
	free_names := receiver_method_name_candidates(Type(typ), 'free', tc.cur_module)
	drop_names := receiver_method_name_candidates(Type(typ), 'drop', tc.cur_module)
	mut found := false
	for idx in tc.top_level_idx {
		node := tc.a.nodes[idx]
		if node.kind != .fn_decl || node.children_count == 0 {
			continue
		}
		is_free := node.value.ends_with('.free')
		if !is_free && !node.value.ends_with('.drop') {
			continue
		}
		names := if is_free { free_names } else { drop_names }
		if !names.any(it == node.value || it.ends_with('.${node.value}')) {
			continue
		}
		if !is_free {
			return false
		}
		receiver := tc.a.child_node(&node, 0)
		if receiver.kind != .param || receiver.op != .dot {
			continue
		}
		found = true
		for i in 1 .. node.children_count {
			if !tc.ownership_drop_stmt_frees_own_field(tc.a.child(&node, i), receiver.value,
				name, mut seen) {
				return false
			}
		}
	}
	return found
}

// ownership_drop_stmt_frees_own_field reports whether the statement `id` of a handwritten
// free() is a `receiver.field.free()` call on a value field of `owner` that releases only its
// own storage, or a block of such calls.
fn (tc &TypeChecker) ownership_drop_stmt_frees_own_field(id flat.NodeId, receiver string, owner u32, mut seen map[u32]bool) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .expr_stmt || node.kind == .block {
		for i in 0 .. node.children_count {
			if !tc.ownership_drop_stmt_frees_own_field(tc.a.child(node, i), receiver, owner, mut
				seen) {
				return false
			}
		}
		return true
	}
	if node.kind != .call || node.children_count != 1 {
		return false
	}
	callee := tc.a.child_node(node, 0)
	if callee.kind != .selector || callee.value != 'free' || callee.children_count != 1 {
		return false
	}
	field_node := tc.a.child_node(callee, 0)
	if field_node.kind != .selector || field_node.children_count != 1 {
		return false
	}
	base := tc.a.child_node(field_node, 0)
	if base.kind != .ident || base.value != receiver
		|| tc.struct_field_is_shared(owner, field_node.value) {
		return false
	}
	for field in tc.struct_fields_for_type(owner) {
		if field.name != field_node.value {
			continue
		}
		field_type := unalias_type(field.typ)
		match field_type {
			String, Array, Map {
				return true
			}
			Struct {
				return !tc.ownership_type_has_explicit_drop(field_type.source_type_id())
					|| tc.ownership_explicit_drop_frees_own_fields(field_type, mut seen)
			}
			else {
				return false
			}
		}
	}
	return false
}

// ownership_copy_drop_is_independent is ownership_copy_has_independent_storage
// for a copy that is only dropped: a reference field (`&T` or `?&T`) is shared
// with the source, and a builtin drop never frees what it points to. A type
// with a handwritten free() or Drop is independent only when it has its own
// clone(), or reaches no reference and its free() only frees its value fields.
fn (tc &TypeChecker) ownership_copy_drop_is_independent(typ Type, mut seen map[u32]bool) bool {
	clean := unalias_type(typ)
	match clean {
		Array {
			return tc.ownership_copy_drop_is_independent(clean.elem_type, mut seen)
		}
		ArrayFixed {
			return tc.ownership_copy_drop_is_independent(clean.elem_type, mut seen)
		}
		Struct {
			// The copy calls a handwritten clone (see __v_default_clone), which
			// gives the copy its own storage, so its free() releases only that.
			clean_type := Type(clean)
			if tc.ownership_type_has_clone_method(&clean_type) {
				return true
			}
			return tc.ownership_field_copy_drop_is_independent(clean, mut seen)
		}
		SumType {
			// The copy clones the variant, like ownership_copy_has_independent_storage.
			name_id := clean.source_type_id()
			if seen[name_id] { return true }
			seen[name_id] = true
			if tc.sum_escape_has_pointer_variant(clean) { return false }
			base_name := tc.sum_base_name(name_id)
			variants := tc.sum_types.type_ids(base_name) or { return false }
			for variant in variants {
				concrete := tc.parse_type(tc.concrete_sum_variant_name(name_id, variant))
				if unalias_type(concrete) is Pointer
					|| !tc.ownership_copy_drop_is_independent(concrete, mut seen) {
					return false
				}
			}
			return true
		}
		else {
			return tc.ownership_copy_has_independent_storage(clean, mut seen)
		}
	}
}

// ownership_field_copy_drop_is_independent is ownership_copy_drop_is_independent for a
// copy of `clean` that is made field by field, even when the struct has its own clone().
fn (tc &TypeChecker) ownership_field_copy_drop_is_independent(clean Struct, mut seen map[u32]bool) bool {
	// A handwritten free() or Drop may release what a shared `&T`
	// field points to, or a resource found through an id or a file
	// descriptor that the copy shares with its source. It is only
	// independent when it reaches no reference and only frees the
	// receiver's own value fields.
	name := clean.source_type_id()
	if tc.ownership_type_has_explicit_drop(name)
		&& !tc.ownership_autofree_drop_frees_own_fields(clean) {
		return false
	}
	if flat.source_type_query(name).has(.c_prefix) || name in tc.unions
		|| tc.type_text_has_generic_placeholder(name) {
		return false
	}
	if seen[name] { return true }
	seen[name] = true
	for field in tc.struct_fields_for_type(name) {
		if tc.struct_field_is_shared(name, field.name) {
			return false
		}
		field_type := unalias_type(field.typ)
		if field_type is Pointer {
			continue
		}
		if field_type is OptionType {
			if unalias_type(field_type.base_type) is Pointer {
				continue
			}
			if !tc.ownership_copy_drop_is_independent(field_type.base_type, mut seen) {
				return false
			}
			continue
		}
		if !tc.ownership_copy_drop_is_independent(field.typ, mut seen) {
			return false
		}
	}
	return true
}

// ownership_own_clone_receiver returns the receiver name when the function at `decl_idx`
// is the `clone()` method of `typ`, and '' otherwise. An implicit copy of the receiver
// inside that method can't call the method, which would call itself without end.
fn (tc &TypeChecker) ownership_own_clone_receiver(decl_idx int, typ Type) string {
	if !tc.valid_node_id(flat.NodeId(decl_idx)) {
		return ''
	}
	fn_node := tc.a.node(flat.NodeId(decl_idx))
	if fn_node.kind != .fn_decl || !fn_node.value.ends_with('.clone') {
		return ''
	}
	struct_type := unalias_type(typ)
	if struct_type !is Struct {
		return ''
	}
	receiver := tc.child_of_kind(fn_node, 0, .param) or { return '' }
	if receiver.is_mut {
		return ''
	}
	receiver_type := unalias_type(unwrap_pointer(tc.parse_type(receiver.typ)))
	return if semantic_types_equal(receiver_type, struct_type) { receiver.value } else { '' }
}

// ownership_own_clone_copies_fields reports whether a copy of `typ` made field by field
// owns all of its storage. The `clone()` of such a type copies its receiver that way; the
// one of any other type shares the receiver's storage, as the source code says.
fn (tc &TypeChecker) ownership_own_clone_copies_fields(typ Type) bool {
	clean := unalias_type(typ)
	if clean !is Struct {
		return false
	}
	mut seen := map[u32]bool{}
	return tc.ownership_field_copy_drop_is_independent(clean as Struct, mut seen)
}

// ownership_reads_own_clone_receiver reports whether `id` reads the whole receiver of the
// `clone()` method of `typ` at `decl_idx`: `v`, `*v`, or a local set from one of them.
fn (tc &TypeChecker) ownership_reads_own_clone_receiver(decl_idx int, id flat.NodeId, typ Type) bool {
	receiver := tc.ownership_own_clone_receiver(decl_idx, typ)
	return receiver != '' && tc.ownership_expr_reads_name(decl_idx, id, receiver, 0)
}

fn (tc &TypeChecker) ownership_expr_reads_name(decl_idx int, id flat.NodeId, name string, depth int) bool {
	mut node := tc.a.node(tc.ownership_unwrap_expr(id))
	for node.children_count == 1 && ((node.kind == .prefix && node.op == .mul)
		|| (node.kind == .block && node.value == 'unsafe')) {
		node = tc.a.node(tc.ownership_unwrap_expr(tc.a.child(node, 0)))
	}
	if node.kind != .ident {
		return false
	}
	return node.value == name || (depth < 8
		&& tc.ownership_local_is_set_from(decl_idx, flat.NodeId(decl_idx), node.value, name, depth + 1))
}

fn (tc &TypeChecker) ownership_local_is_set_from(decl_idx int, id flat.NodeId, local string, name string, depth int) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind in [.fn_literal, .lambda_expr] {
		return false
	}
	if node.kind == .decl_assign && node.children_count == 2 {
		lhs := tc.a.child_node(node, 0)
		if lhs.kind == .ident && lhs.value == local {
			return tc.ownership_expr_reads_name(decl_idx, tc.a.child(node, 1), name, depth)
		}
	}
	for i in 0 .. node.children_count {
		if tc.ownership_local_is_set_from(decl_idx, tc.a.child(node, i), local, name, depth) {
			return true
		}
	}
	return false
}

// ownership_shares_own_clone_receiver reports whether `id` reads the receiver of the
// `clone()` being checked and a copy of it would share storage with the receiver. Such a
// copy stays an alias that nothing frees.
fn (tc &TypeChecker) ownership_shares_own_clone_receiver(id flat.NodeId, typ Type) bool {
	return tc.autofree_mode && tc.ownership_reads_own_clone_receiver(tc.cur_fn_node_id, id, typ)
		&& !tc.ownership_own_clone_copies_fields(typ)
}

// ownership_copies_own_clone_receiver_fields reports whether an implicit copy of `id` in
// the function at `decl_idx` has to be made field by field, because `id` reads the
// receiver of the type's own `clone()`.
pub fn (tc &TypeChecker) ownership_copies_own_clone_receiver_fields(decl_idx int, id flat.NodeId, typ Type) bool {
	return tc.autofree_mode && tc.valid_node_id(id)
		&& tc.ownership_reads_own_clone_receiver(decl_idx, id, typ)
		&& tc.ownership_own_clone_copies_fields(typ)
}

// ownership_autofree_copies_pointer_receiver_field is
// ownership_autofree_copies_parameter_storage for a field of an immutable
// pointer receiver.
fn (tc &TypeChecker) ownership_autofree_copies_pointer_receiver_field(fn_name string, id flat.NodeId, typ Type) bool {
	if !tc.autofree_mode || unalias_type(typ) is Pointer
		|| !tc.ownership_type_requires_destruction(typ)
		|| tc.ownership_borrowed_copy_missing_clone(id, typ) != none {
		return false
	}
	mut seen := map[u32]bool{}
	if !tc.ownership_copy_drop_is_independent(typ, mut seen) { return false }
	decl := tc.visible_mutation_fn_decl(fn_name, tc.cur_module) or { return false }
	fn_node := tc.a.node(flat.NodeId(decl.idx))
	return !fn_node.skip_ownership_drops()
		&& !tc.declaration_has_attribute(flat.NodeId(decl.idx), 'manualfree')
		&& !tc.ownership_fn_keeps_value_semantics(*fn_node)
}

// A returned struct value receiver borrows the caller's fields. Give the result
// the same independent storage as an aggregate that stores the receiver.
fn (tc &TypeChecker) ownership_autofree_copies_returned_receiver(fn_name string, id flat.NodeId, typ Type) bool {
	if !tc.autofree_mode || unalias_type(typ) !is Struct || !tc.valid_node_id(id) {
		return false
	}
	return_type := tc.fn_ret_types[fn_name] or { return false }
	if !semantic_types_equal(typ, return_type) { return false }
	node := tc.a.node(tc.ownership_unwrap_expr(id))
	if node.kind != .ident { return false }
	decl := tc.visible_mutation_fn_decl(fn_name, tc.cur_module) or { return false }
	fn_node := tc.a.node(flat.NodeId(decl.idx))
	if !fn_node.value.contains('.') { return false }
	receiver := tc.visible_mutation_fn_param(decl, 0) or { return false }
	return node.value == receiver.value
		&& tc.ownership_autofree_copies_parameter_storage(fn_name, 0, id, typ)
}

fn (tc &TypeChecker) ownership_reads_visible_value_parameter(id flat.NodeId) bool {
	if !tc.valid_node_id(id) { return false }
	node := tc.a.node(tc.ownership_unwrap_expr(id))
	if node.kind != .ident { return false }
	param_owner := tc.fn_context.value_param_owners[node.value] or { return false }
	owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(node.value)) or { return false }
	return voidptr(owner.scope) == voidptr(param_owner.scope) && owner.index == param_owner.index
		&& owner.generation == param_owner.generation
}

// A function that returns a string can return its by-value string parameter on
// one path and a new string on another, so -autofree gives the caller a copy of
// the parameter: the caller then owns every result, and frees its argument and
// the result separately.
fn (tc &TypeChecker) ownership_autofree_returns_string_param_copy(fn_name string, param_idx int, id flat.NodeId, typ Type) bool {
	if !tc.autofree_mode || unalias_type(typ) !is String {
		return false
	}
	return_type := tc.fn_ret_types[fn_name] or { return false }
	return tc.ownership_return_type_carries_string(return_type)
		&& tc.ownership_autofree_copies_parameter_storage(fn_name, param_idx, id, typ)
}

// ownership_autofree_returns_mut_array_param_copy reports `return values` of a `mut values
// []T` parameter in a function that returns an array. The return clones the array (see
// array_storage_source_is_mut_param in the transformer), so the caller owns the result.
// Every other return must give the caller new storage too: a returned `h.values` still
// belongs to `h`, and the caller must not free it.
fn (mut tc TypeChecker) ownership_autofree_returns_mut_array_param_copy(fn_name string, param_idx int, typ Type, local_types map[string]Type) bool {
	if !tc.autofree_mode || !tc.ownership_call_param_is_mut(fn_name, param_idx) {
		return false
	}
	param := unalias_type(typ)
	array := unalias_type(if param is Pointer { *param.base_type } else { param })
	if array !is Array || !tc.ownership_type_requires_destruction(array) {
		return false
	}
	ret := unalias_type(unwrap_option_or_result(unalias_type(tc.fn_ret_types[fn_name] or {
		return false
	})))
	if ret !is Array || ret.source_type_id() != array.source_type_id() {
		return false
	}
	decl := tc.visible_mutation_fn_decl(fn_name, tc.cur_module) or { return false }
	fn_node := *tc.a.node(flat.NodeId(decl.idx))
	mut returns := []flat.NodeId{}
	tc.ownership_collect_returns(&fn_node, false, mut returns)
	for value in returns {
		if !tc.ownership_returned_mut_array_param(fn_node, value, ret)
			&& !tc.ownership_prescan_returns_new_array(value, local_types) {
			return false
		}
	}
	return returns.len > 0
}

// ownership_prescan_returns_new_array reports a returned array literal that owns all of its
// storage, or an error or `none`, which carries no array.
fn (mut tc TypeChecker) ownership_prescan_returns_new_array(value flat.NodeId, local_types map[string]Type) bool {
	id := tc.ownership_unwrap_expr(value)
	if !tc.valid_node_id(id) { return false }
	if tc.a.node(id).kind == .none_expr || tc.ownership_call_is_builtin_error_ctor(id, tc.cur_module) {
		return true
	}
	return tc.a.node(id).kind in [.array_literal, .array_init]
		&& (tc.ownership_prescan_array_is_empty(id)
			|| tc.ownership_prescan_fresh_array_element(id, local_types))
}

// ownership_autofree_returns_string_param_copy_in_body is
// ownership_autofree_returns_string_param_copy for a return in the body of the
// current function.
fn (tc &TypeChecker) ownership_autofree_returns_string_param_copy_in_body(id flat.NodeId, typ Type) bool {
	if !tc.autofree_mode || unalias_type(typ) !is String {
		return false
	}
	return_type := tc.fn_ret_types[tc.ownership.cur_fn] or { return false }
	return tc.ownership_return_type_carries_string(return_type)
		&& tc.ownership_autofree_copies_string_parameter(id, typ)
}

fn (tc &TypeChecker) ownership_autofree_copies_string_parameter(id flat.NodeId, typ Type) bool {
	if typ !is String {
		return false
	}
	return tc.ownership_autofree_copies_value_parameter(id, typ)
}

// ownership_autofree_returns_value_param_copy_in_body is the counterpart of
// ownership_autofree_returns_string_param_copy_in_body for fn literals and lambdas: a
// literal that returns its by-value parameter also returns storage that its caller (for
// example `array.map`, which passes borrowed elements) keeps owning, so the returned
// value needs an independent copy. A named function keeps the caller-side handling of
// returned parameters, which moves a fresh argument into the result without a copy.
fn (tc &TypeChecker) ownership_autofree_returns_value_param_copy_in_body(id flat.NodeId, typ Type) bool {
	if !tc.autofree_mode || !tc.ownership_type_requires_destruction(typ) {
		return false
	}
	if _ := tc.fn_ret_types[tc.ownership.cur_fn] {
		return false
	}
	// A fn literal has no fn_ret_types entry under its ownership name. A direct
	// by-value read of its parameter is the value it returns, converted to the
	// declared return type by the ordinary rules.
	_ := tc.ownership_fn_literal_node(tc.ownership.cur_fn) or { return false }
	return tc.ownership_autofree_copies_value_parameter(id, typ)
}

// ownership_autofree_returns_mixed_param_copy reports `return p` of a by-value struct
// parameter in a named function that returns an update of a parameter, `T{...p, f: value}`,
// on another path. The caller cannot tell which one it gets, so under -autofree the return
// copies `p`, and the caller owns every result. Every other function keeps the caller-side
// copy (see ownership_autofree_returns_value_param_copy_in_body): that one can leak a new
// value, but it never frees storage that the function still shares with its argument.
fn (tc &TypeChecker) ownership_autofree_returns_mixed_param_copy(fn_name string, param_idx int, id flat.NodeId, typ Type) bool {
	if !tc.autofree_mode || typ !is Struct || !tc.ownership_type_requires_destruction(typ) {
		return false
	}
	if _ := tc.ownership_fn_literal_node(fn_name) { return false }
	ret := unwrap_option_or_result(tc.fn_ret_types[fn_name] or { return false })
	if ret !is Struct || ret.source_type_id() != typ.source_type_id() { return false }
	return tc.ownership_autofree_copies_parameter_storage(fn_name, param_idx, id, typ)
		&& tc.ownership_fn_returns_param_or_update(fn_name, ret)
}

// ownership_autofree_returns_mixed_param_copy_in_body is
// ownership_autofree_returns_mixed_param_copy for a return in the body of the current
// function.
fn (tc &TypeChecker) ownership_autofree_returns_mixed_param_copy_in_body(id flat.NodeId, typ Type) bool {
	if !tc.autofree_mode || !tc.ownership_reads_visible_value_parameter(id) { return false }
	fn_name := tc.ownership.cur_fn
	name := tc.a.node(tc.ownership_unwrap_expr(id)).value
	param_idx := tc.ownership_param_index(fn_name, name) or { return false }
	return tc.ownership_autofree_returns_mixed_param_copy(fn_name, param_idx, id, typ)
}

// OwnershipMixedReturn classifies the values that a named function returns.
enum OwnershipMixedReturn {
	failure // no value: `none` or an error
	param   // a by-value parameter of the return type, which the return can copy
	update  // an update of such a parameter, which owns all of its fields
	unknown // anything else, which may alias storage that the function does not own
}

// ownership_join_mixed_returns classifies the results of two paths together.
fn ownership_join_mixed_returns(a OwnershipMixedReturn, b OwnershipMixedReturn) OwnershipMixedReturn {
	return if int(a) > int(b) { a } else { b }
}

// ownership_fn_returns_param_or_update reports whether the named function returns an update
// of a by-value parameter of the return type `ret` on some path, and only such updates and
// parameters on the others. The answer comes from the declaration, so it is the same before
// and after the body is checked.
fn (tc &TypeChecker) ownership_fn_returns_param_or_update(fn_name string, ret Type) bool {
	decl := tc.visible_mutation_fn_decl(fn_name, tc.cur_module) or { return false }
	decl_id := flat.NodeId(decl.idx)
	fn_node := tc.a.node(decl_id)
	// An instance of a generic function can lose the copies of the values that it stores.
	if tc.infer_decl_generic_param_ids(*fn_node).len > 0 { return false }
	mut params := map[string]Type{}
	for i in 0 .. fn_node.children_count {
		param := tc.child_of_kind(fn_node, i, .param) or { continue }
		if param.value.len == 0 || param.is_mut || param.op == .amp
			|| tc.ownership_subtree_rebinds_parameter(decl_id, param.value) {
			continue
		}
		params[param.value] = tc.parse_type(param.typ)
	}
	mut result := OwnershipMixedReturn.failure
	for i in 0 .. fn_node.children_count {
		result = ownership_join_mixed_returns(result, tc.ownership_mixed_returns(tc.a.child(fn_node, i),
			ret, params, false, false))
	}
	return result == .update
}

// ownership_mixed_returns classifies the values of all `return` statements under `id`. The
// values that a `return` reads in an `unsafe` block are not copied, so a function with such a
// `return`, or with an `unsafe` block in a returned value, is not covered.
fn (tc &TypeChecker) ownership_mixed_returns(id flat.NodeId, ret Type, params map[string]Type, in_unsafe bool, in_return bool) OwnershipMixedReturn {
	if !tc.valid_node_id(id) { return .failure }
	node := tc.a.node(id)
	if node.kind in [.fn_literal, .lambda_expr, .fn_decl] { return .failure }
	is_unsafe := node.kind == .block && node.value == 'unsafe'
	is_return := node.kind == .return_stmt
	if (is_unsafe && in_return) || (is_return && in_unsafe) { return .unknown }
	mut result := OwnershipMixedReturn.failure
	if is_return && node.children_count > 0 {
		if node.children_count > 1 { return .unknown }
		result = tc.ownership_mixed_return(tc.a.child(node, 0), ret, params)
	}
	for i in 0 .. node.children_count {
		if result == .unknown { break }
		result = ownership_join_mixed_returns(result, tc.ownership_mixed_returns(tc.a.child(node, i),
			ret, params, in_unsafe || is_unsafe, in_return || is_return))
	}
	return result
}

// ownership_mixed_return classifies one returned value.
fn (tc &TypeChecker) ownership_mixed_return(expr_id flat.NodeId, ret Type, params map[string]Type) OwnershipMixedReturn {
	id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(id) { return .unknown }
	node := tc.a.node(id)
	match node.kind {
		.none_expr {
			return .failure
		}
		.call {
			return if tc.ownership_call_is_builtin_error_ctor(id, tc.cur_module) {
				.failure
			} else {
				.unknown
			}
		}
		.ident {
			typ := params[node.value] or { return .unknown }
			return if ownership_is_struct_type(typ, ret) { .param } else { .unknown }
		}
		.if_expr, .match_stmt {
			// Without an `else`, a missing branch has no value.
			if node.kind == .if_expr && node.children_count < 3 { return .unknown }
			mut result := OwnershipMixedReturn.failure
			for i in 1 .. node.children_count {
				tail := tc.branch_tail_expr_id(tc.a.child(node, i))
				result = ownership_join_mixed_returns(result, tc.ownership_mixed_return(tail, ret,
					params))
			}
			// A branch copies a parameter only when another branch gives a new value (see
			// ownership_conditional_branches_only_borrow).
			return if result == .param { .unknown } else { result }
		}
		.assoc {
			return if tc.ownership_param_update_owns_fields(node, ret, params) {
				.update
			} else {
				.unknown
			}
		}
		else {
			return .unknown
		}
	}
}

// ownership_param_update_owns_fields reports whether the struct update `node` copies one of
// `params` and replaces only fields that need no destruction, or `string` fields with a new
// string. An update that is spelled with a struct alias is not covered.
fn (tc &TypeChecker) ownership_param_update_owns_fields(node &flat.Node, ret Type, params map[string]Type) bool {
	if node.source_value_id() == 0 || node.children_count == 0 { return false }
	written := tc.parse_type(node.source_value_id())
	if !ownership_is_struct_type(written, ret) { return false }
	base := tc.a.node(tc.ownership_unwrap_expr(tc.a.child(node, 0)))
	if base.kind != .ident { return false }
	base_type := params[base.value] or { return false }
	if !ownership_is_struct_type(base_type, ret) { return false }
	for i in 1 .. node.children_count {
		field := tc.child_of_kind(node, i, .field_init) or { return false }
		if field.children_count != 1 { return false }
		typ := tc.struct_field_type(ret.source_type_id(), field.value) or { return false }
		if typ is String {
			value := tc.ownership_unwrap_expr(tc.a.child(field, 0))
			if !tc.valid_node_id(value) { return false }
			match tc.a.node(value).kind {
				.string_literal, .infix {
					if !tc.ownership_is_plain_string(value, params) { return false }
				}
				.string_interp {
					// An interpolation of a single part can be the part itself.
					if tc.a.node(value).children_count < 2
						|| !tc.ownership_string_interp_allocates(value) {
						return false
					}
				}
				else {
					return false
				}
			}
		} else if unalias_type(typ) is String || tc.ownership_type_requires_destruction(typ) {
			return false
		}
	}
	return true
}

// ownership_is_struct_type reports whether `typ` is the struct `ret` itself, not an alias.
fn ownership_is_struct_type(typ Type, ret Type) bool {
	return typ is Struct && typ.source_type_id() == ret.source_type_id()
}

// ownership_is_plain_string reports whether the syntax and the types of `params` show that
// `expr_id` has the type `string`. A `+` of such values builds a new string, but an alias of
// `string` can declare a `+` that returns one of its operands.
fn (tc &TypeChecker) ownership_is_plain_string(expr_id flat.NodeId, params map[string]Type) bool {
	id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(id) { return false }
	node := tc.a.node(id)
	match node.kind {
		.string_literal, .string_interp {
			return true
		}
		.infix {
			return node.op == .plus && node.children_count == 2
				&& tc.ownership_is_plain_string(tc.a.child(node, 0), params)
				&& tc.ownership_is_plain_string(tc.a.child(node, 1), params)
		}
		.ident {
			typ := params[node.value] or { return false }
			return typ is String
		}
		.selector {
			if node.children_count != 1 { return false }
			base := tc.a.node(tc.ownership_unwrap_expr(tc.a.child(node, 0)))
			if base.kind != .ident { return false }
			base_type := params[base.value] or { return false }
			if base_type !is Struct { return false }
			typ := tc.struct_field_type(base_type.source_type_id(), node.value) or { return false }
			return typ is String
		}
		else {
			return false
		}
	}
}

// ownership_autofree_copies_value_parameter reports whether `id` reads a visible
// by-value parameter whose storage -autofree copies when it is stored (see
// ownership_autofree_copies_parameter_storage).
fn (tc &TypeChecker) ownership_autofree_copies_value_parameter(id flat.NodeId, typ Type) bool {
	if !tc.autofree_mode || !tc.ownership_reads_visible_value_parameter(id) {
		return false
	}
	fn_name := tc.ownership.cur_fn
	name := tc.a.node(tc.ownership_unwrap_expr(id)).value
	param_idx := tc.ownership_param_index(fn_name, name) or { return false }
	return tc.ownership_autofree_copies_parameter_storage(fn_name, param_idx, id, typ)
}

// ownership_param_index returns the declaration index of the parameter `name` of
// `fn_name`. A fn literal or lambda has no separate declaration, so its parameters
// are read from the literal node itself.
fn (tc &TypeChecker) ownership_param_index(fn_name string, name string) ?int {
	if literal := tc.ownership_fn_literal_node(fn_name) {
		mut idx := 0
		for i in 0 .. literal.children_count {
			param := tc.a.child_node(&literal, i)
			if param.kind != .param { continue }
			if param.value == name {
				return idx
			}
			idx++
		}
		return none
	}
	decl := tc.visible_mutation_fn_decl(fn_name, tc.cur_module) or { return none }
	fn_node := tc.a.node(flat.NodeId(decl.idx))
	mut idx := 0
	for i in 0 .. fn_node.children_count {
		param := tc.a.child_node(fn_node, i)
		if param.kind != .param { continue }
		if param.value == name {
			return idx
		}
		idx++
	}
	return none
}

fn (mut tc TypeChecker) ownership_prescan_returns_in(fn_name string, id flat.NodeId, param_names []string, mut owned_locals map[string]bool, mut local_types map[string]Type) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.nodes[int(id)]
	if node.kind in [.fn_literal, .lambda_expr] {
		return
	}
	if node.kind == .defer_stmt {
		return
	}
	if node.kind == .call {
		_ := tc.ownership_prescan_expr_for_owned_calls(id, mut owned_locals, mut local_types)
		return
	}
	if node.kind == .return_stmt {
		tc.ownership_prescan_note_map_return(node, param_names, local_types)
		// An owned local moves into the first slot that returns it, as in body checking.
		// Later slots of `return name, name` share that storage instead of owning it too.
		mut returned_locals := map[string]bool{}
		for i in 0 .. node.children_count {
			expr_id := tc.a.child(&node, i)
			clean_expr_id := tc.ownership_unwrap_expr(expr_id)
			expr_node := *tc.a.node(clean_expr_id)
			if expr_node.kind == .ident && expr_node.value in returned_locals {
				continue
			}
			if expr_node.kind == .fn_literal {
				tc.ownership_prescan_returned_fn_literal(fn_name, clean_expr_id, expr_node)
			}
			if fn_value := tc.ownership_fn_value_name_from_expr(expr_id) {
				tc.ownership_note_fn_return_fn_value(fn_name, fn_value)
			} else if fn_value := tc.ownership_fn_return_fn_value_from_call(expr_id) {
				tc.ownership_note_fn_return_fn_value(fn_name, fn_value)
			}
			if tc.ownership_prescan_return_copies_mut_array(fn_name, expr_id, param_names, local_types)
				|| tc.ownership_copies_receiver_array_field(fn_name, clean_expr_id, expr_node, local_types) {
				tc.ownership_state().mark_fn_return_owned(fn_name)
				tc.ownership_add_fn_return_slot(fn_name, i)
				continue
			}
			if expr_node.kind == .ident && expr_node.value !in owned_locals
				&& tc.ownership_autofree_copies_returned_receiver(fn_name, expr_id,
					local_types[expr_node.value] or { Type(Unknown{}) }) {
				tc.ownership_state().mark_fn_return_owned(fn_name)
				tc.ownership_add_fn_return_slot(fn_name, i)
				continue
			}
			tc.ownership_prescan_return_param_sources(fn_name, expr_id, i, param_names, local_types)
			tc.ownership_prescan_return_aggregate_literal_descendants(fn_name, i, '', expr_id, param_names, mut owned_locals, mut local_types)
			tc.ownership_prescan_add_return_owned_descendants_from_expr(fn_name, i, expr_id, mut owned_locals, local_types)
			expr_owned := if expr_node.kind == .ident {
				expr_node.value !in param_names && expr_node.value in owned_locals
			} else if tc.ownership_prescan_owned_local_string_field(fn_name, clean_expr_id,
				node, param_names, owned_locals, local_types)
			{
				true
			} else if tc.autofree_mode && expr_node.kind == .array_init
				&& expr_node.children_count == 0 {
				// An empty array literal (`[]T{}`) is a new value, so the caller can
				// drop it like any other returned array.
				true
			} else if expr_node.kind == .fn_literal || expr_node.children_count == 0
				&& expr_node.kind !in [.struct_init, .assoc] {
				false
			} else {
				mut return_owned_locals, mut return_local_types := ownership_clone_prescan_branch(owned_locals, local_types)
				for pname in param_names {
					return_owned_locals.delete(pname)
				}
				saved_prescan_return := tc.ownership_state().prescan_return_expr
				tc.ownership_state().prescan_return_expr = true
				owned := tc.ownership_prescan_expr_for_owned_calls(expr_id, mut return_owned_locals, mut return_local_types)
				tc.ownership_state().prescan_return_expr = saved_prescan_return
				owned
			}
			if tc.ownership_expr_is_to_owned_call(expr_id)
				|| tc.ownership_expr_is_ownership_call(expr_id) || expr_owned
				|| tc.ownership_type_is_owned(tc.resolve_type(expr_id)) {
				mut st := tc.ownership_state()
				st.mark_fn_return_owned(fn_name)
				call_name := tc.ownership_prescan_return_call_name(expr_id, local_types)
				for slot_idx in tc.ownership_return_slot_indices(expr_id, i, call_name) {
					tc.ownership_add_fn_return_slot(fn_name, slot_idx)
				}
				if expr_node.kind == .ident && expr_owned {
					returned_locals[expr_node.value] = true
				}
			}
		}
		return
	}
	if node.kind == .expr_stmt {
		if node.children_count > 0 {
			inner_id := tc.a.child(&node, 0)
			if tc.valid_node_id(inner_id) && tc.a.nodes[int(inner_id)].kind == .select_stmt {
				tc.ownership_prescan_returns_in(fn_name, inner_id, param_names, mut owned_locals, mut local_types)
				return
			}
		}
		_ := tc.ownership_prescan_expr_for_owned_calls(id, mut owned_locals, mut local_types)
		return
	}
	if node.kind == .block {
		tc.ownership_prescan_returns_in_sequence(fn_name, node, 0, param_names, mut owned_locals, mut local_types)
		return
	}
	if node.kind == .match_branch {
		body_start := if node.value == 'else' { 0 } else { node.value.int() }
		tc.ownership_prescan_returns_in_sequence(fn_name, node, body_start, param_names, mut owned_locals, mut local_types)
		return
	}
	if node.kind == .select_branch {
		tc.ownership_prescan_returns_in_sequence(fn_name, node, tc.ownership_select_branch_body_start(node), param_names, mut owned_locals, mut local_types)
		return
	}
	if node.kind == .if_expr {
		tc.ownership_prescan_if_returns_in(fn_name, node, param_names, mut owned_locals, mut local_types)
		return
	}
	if node.kind == .match_stmt {
		tc.ownership_prescan_match_returns_in(fn_name, node, param_names, mut owned_locals, mut local_types)
		return
	}
	if node.kind == .select_stmt {
		tc.ownership_prescan_select_returns_in(fn_name, node, param_names, mut owned_locals, mut local_types)
		return
	}
	if node.kind == .for_stmt {
		tc.ownership_prescan_for_returns_in(fn_name, node, param_names, mut owned_locals, mut local_types)
		return
	}
	if node.kind == .for_in_stmt {
		tc.ownership_prescan_for_in_returns_in(fn_name, node, param_names, mut owned_locals, mut local_types)
		return
	}
	if node.kind in [.decl_assign, .assign, .selector_assign, .index_assign] {
		tc.ownership_prescan_assign_for_owned_calls(node, mut owned_locals, mut local_types)
		return
	}
	for i in 0 .. node.children_count {
		tc.ownership_prescan_returns_in(fn_name, tc.a.child(&node, i), param_names, mut owned_locals, mut local_types)
	}
}

// ownership_prescan_note_map_return records whether a return of the prescanned -autofree map
// function gives the caller a new map: a map literal of fresh entries, or a local that only
// ever holds such literals, which autofree would otherwise drop at its scope exit.
fn (mut tc TypeChecker) ownership_prescan_note_map_return(node flat.Node, param_names []string, local_types map[string]Type) {
	mut st := tc.ownership_state()
	if st.prescan_map_returns in [.not_tracked, .not_fresh] {
		return
	}
	mut fresh := false
	if node.children_count == 1 {
		id := tc.ownership_unwrap_expr(tc.a.child(&node, 0))
		expr := tc.a.node(id)
		if expr.kind == .map_init {
			fresh = tc.ownership_prescan_fresh_map_literal(id, local_types)
		} else if expr.kind == .ident {
			// Checked against the whole function once it is prescanned.
			fresh = expr.value !in param_names
			if fresh && expr.value !in st.prescan_map_locals {
				st.prescan_map_locals << expr.value
			}
		}
	}
	st.prescan_map_returns = if fresh { .all_fresh } else { .not_fresh }
}

// ownership_prescan_fresh_map_literal reports whether `id` is a map literal whose keys and
// values are all fresh, so the map it builds owns everything in it.
fn (mut tc TypeChecker) ownership_prescan_fresh_map_literal(id flat.NodeId, local_types map[string]Type) bool {
	expr := tc.a.node(tc.ownership_unwrap_expr(id))
	if expr.kind != .map_init {
		return false
	}
	for i in 0 .. expr.children_count {
		if !tc.ownership_prescan_fresh_array_element(tc.a.child(expr, i), local_types) {
			return false
		}
	}
	return true
}

// ownership_prescan_map_local_stays_fresh reports whether every use of the local `name` in
// `id` keeps it the only owner of a map literal: each declaration or assignment gives it a
// fresh map literal, and otherwise it is only returned alone, indexed, used as a receiver,
// iterated or compared. Any other use, such as an assignment from other storage on some
// path, a move into an aggregate or a call argument (`keep.insert(0, m)` stores it), can
// leave the returned map without its own storage, so the caller must not drop it. `declared` is set
// once a declaration of `name` is seen.
fn (mut tc TypeChecker) ownership_prescan_map_local_stays_fresh(id flat.NodeId, name string, local_types map[string]Type, mut declared bool) bool {
	if !tc.valid_node_id(id) {
		return true
	}
	node := tc.a.node(id)
	for i in 0 .. node.children_count {
		child_id := tc.a.child(node, i)
		if !tc.valid_node_id(child_id) {
			continue
		}
		child := tc.a.node(child_id)
		if child.kind == .ident && child.value == name {
			allowed := match node.kind {
				.decl_assign, .assign {
					i == 0 && node.children_count == 2
						&& tc.ownership_prescan_fresh_map_literal(tc.a.child(node, 1), local_types)
				}
				.return_stmt {
					node.children_count == 1
				}
				.index, .selector {
					i == 0
				}
				.for_in_stmt {
					i > 0
				}
				.in_expr {
					true
				}
				.infix {
					node.op in [.eq, .ne]
				}
				else {
					false
				}
			}
			if !allowed {
				return false
			}
			if node.kind == .decl_assign {
				declared = true
			}
			continue
		}
		if !tc.ownership_prescan_map_local_stays_fresh(child_id, name, local_types, mut
			declared)
		{
			return false
		}
	}
	return true
}

fn (mut tc TypeChecker) ownership_prescan_returns_in_sequence(fn_name string, node flat.Node, body_start int, param_names []string, mut owned_locals map[string]bool, mut local_types map[string]Type) {
	start := if body_start < 0 { 0 } else { body_start }
	for i in start .. node.children_count {
		stmt_id := tc.a.child(&node, i)
		tc.ownership_prescan_returns_in(fn_name, stmt_id, param_names, mut owned_locals, mut local_types)
		if tc.ownership_stmt_definitely_exits_statement_sequence(stmt_id) {
			return
		}
	}
}

fn (mut tc TypeChecker) ownership_prescan_if_returns_in(fn_name string, node flat.Node, param_names []string, mut owned_locals map[string]bool, mut local_types map[string]Type) {
	if node.children_count == 0 {
		return
	}
	_ := tc.ownership_prescan_expr_for_owned_calls(tc.a.child(&node, 0), mut owned_locals, mut local_types)
	mut branch_owned := []map[string]bool{}
	mut branch_types := []map[string]Type{}
	if node.children_count > 1 {
		then_id := tc.a.child(&node, 1)
		mut then_owned, mut then_types := ownership_clone_prescan_branch(owned_locals, local_types)
		tc.ownership_prescan_returns_in(fn_name, then_id, param_names, mut then_owned, mut then_types)
		if !tc.stmt_definitely_returns(then_id) {
			branch_owned << then_owned
			branch_types << then_types
		}
	}
	if node.children_count > 2 {
		else_id := tc.a.child(&node, 2)
		mut else_owned, mut else_types := ownership_clone_prescan_branch(owned_locals, local_types)
		tc.ownership_prescan_returns_in(fn_name, else_id, param_names, mut else_owned, mut else_types)
		if !tc.stmt_definitely_returns(else_id) {
			branch_owned << else_owned
			branch_types << else_types
		}
	} else {
		branch_owned << owned_locals
		branch_types << local_types
	}
	tc.ownership_prescan_merge_branch_states(branch_owned, branch_types, mut owned_locals, mut local_types)
}

fn (mut tc TypeChecker) ownership_prescan_match_returns_in(fn_name string, node flat.Node, param_names []string, mut owned_locals map[string]bool, mut local_types map[string]Type) {
	if node.children_count == 0 {
		return
	}
	_ := tc.ownership_prescan_expr_for_owned_calls(tc.a.child(&node, 0), mut owned_locals, mut local_types)
	mut branch_owned := []map[string]bool{}
	mut branch_types := []map[string]Type{}
	mut has_else := false
	for i in 1 .. node.children_count {
		branch_id := tc.a.child(&node, i)
		if !tc.valid_node_id(branch_id) {
			continue
		}
		branch := tc.a.nodes[int(branch_id)]
		if branch.kind != .match_branch {
			continue
		}
		if branch.value == 'else' {
			has_else = true
		}
		mut cur_owned, mut cur_types := ownership_clone_prescan_branch(owned_locals, local_types)
		tc.ownership_prescan_returns_in(fn_name, branch_id, param_names, mut cur_owned, mut cur_types)
		if !tc.match_branch_definitely_returns(branch) {
			branch_owned << cur_owned
			branch_types << cur_types
		}
	}
	if !has_else && !tc.match_covers_all_variants(node) {
		branch_owned << owned_locals
		branch_types << local_types
	}
	tc.ownership_prescan_merge_branch_states(branch_owned, branch_types, mut owned_locals, mut local_types)
}

fn (mut tc TypeChecker) ownership_prescan_select_returns_in(fn_name string, node flat.Node, param_names []string, mut owned_locals map[string]bool, mut local_types map[string]Type) {
	mut branch_owned := []map[string]bool{}
	mut branch_types := []map[string]Type{}
	for i in 0 .. node.children_count {
		branch_id := tc.a.child(&node, i)
		if !tc.valid_node_id(branch_id) {
			continue
		}
		branch := tc.a.nodes[int(branch_id)]
		if branch.kind != .select_branch {
			mut cur_owned, mut cur_types := ownership_clone_prescan_branch(owned_locals, local_types)
			tc.ownership_prescan_returns_in(fn_name, branch_id, param_names, mut cur_owned, mut cur_types)
			if !tc.ownership_stmt_definitely_exits_statement_sequence(branch_id) {
				branch_owned << cur_owned
				branch_types << cur_types
			}
			continue
		}
		mut cur_owned, mut cur_types := ownership_clone_prescan_branch(owned_locals, local_types)
		tc.ownership_prescan_returns_in(fn_name, branch_id, param_names, mut cur_owned, mut cur_types)
		if !tc.ownership_select_branch_definitely_exits_statement_sequence(branch) {
			branch_owned << cur_owned
			branch_types << cur_types
		}
	}
	tc.ownership_prescan_merge_branch_states(branch_owned, branch_types, mut owned_locals, mut local_types)
}

fn (mut tc TypeChecker) ownership_prescan_for_returns_in(fn_name string, node flat.Node, param_names []string, mut owned_locals map[string]bool, mut local_types map[string]Type) {
	if node.children_count > 0 {
		init_id := tc.a.child(&node, 0)
		if tc.valid_node_id(init_id) && tc.a.nodes[int(init_id)].kind != .empty {
			tc.ownership_prescan_returns_in(fn_name, init_id, param_names, mut owned_locals, mut local_types)
		}
	}
	if node.children_count > 1 {
		cond_id := tc.a.child(&node, 1)
		if tc.valid_node_id(cond_id) && tc.a.nodes[int(cond_id)].kind != .empty {
			_ := tc.ownership_prescan_expr_for_owned_calls(cond_id, mut owned_locals, mut local_types)
		}
	}
	mut branch_owned := []map[string]bool{}
	mut branch_types := []map[string]Type{}
	mut body_owned, mut body_types := ownership_clone_prescan_branch(owned_locals, local_types)
	tc.ownership_prescan_returns_in_sequence(fn_name, node, 3, param_names, mut body_owned, mut body_types)
	if node.children_count > 2 && tc.ownership_statement_sequence_can_reach_loop_post(node, 3) {
		post_id := tc.a.child(&node, 2)
		if tc.valid_node_id(post_id) && tc.a.nodes[int(post_id)].kind != .empty {
			tc.ownership_prescan_returns_in(fn_name, post_id, param_names, mut body_owned, mut body_types)
		}
	}
	if !tc.ownership_statement_sequence_definitely_returns(node, 3) {
		branch_owned << body_owned
		branch_types << body_types
	}
	loop_may_skip_body := node.children_count > 1 && tc.a.child_node(&node, 1).kind != .empty
	if loop_may_skip_body {
		branch_owned << owned_locals
		branch_types << local_types
	}
	tc.ownership_prescan_merge_branch_states(branch_owned, branch_types, mut owned_locals, mut local_types)
}

fn (mut tc TypeChecker) ownership_prescan_for_in_returns_in(fn_name string, node flat.Node, param_names []string, mut owned_locals map[string]bool, mut local_types map[string]Type) {
	if node.children_count < 3 {
		return
	}
	header := node.value.int()
	container_id := tc.a.child(&node, 2)
	_ := tc.ownership_prescan_expr_for_owned_calls(container_id, mut owned_locals, mut local_types)
	if header == 4 && node.children_count > 3 {
		range_end_id := tc.a.child(&node, 3)
		_ := tc.ownership_prescan_expr_for_owned_calls(range_end_id, mut owned_locals, mut local_types)
	}
	mut branch_owned := []map[string]bool{}
	mut branch_types := []map[string]Type{}
	mut body_owned, mut body_types := ownership_clone_prescan_branch(owned_locals, local_types)
	tc.ownership_prescan_returns_in_sequence(fn_name, node, header, param_names, mut body_owned, mut body_types)
	if !tc.ownership_statement_sequence_definitely_returns(node, header) {
		branch_owned << body_owned
		branch_types << body_types
	}
	branch_owned << owned_locals
	branch_types << local_types
	tc.ownership_prescan_merge_branch_states(branch_owned, branch_types, mut owned_locals, mut local_types)
}

// The branch is discarded or merged while the source is still live. Its
// mutations never change the source, and the merged maps own their keys.
fn ownership_clone_prescan_branch(owned_locals map[string]bool, local_types map[string]Type) (map[string]bool, map[string]Type) {
	mut branch_owned := map[string]bool{}
	mut branch_types := map[string]Type{}
	unsafe {
		map_clone_sharing_keys(&branch_owned, &owned_locals)
		map_clone_sharing_keys(&branch_types, &local_types)
	}
	return branch_owned, branch_types
}

fn (mut tc TypeChecker) ownership_prescan_merge_branch_states(branch_owned []map[string]bool, branch_types []map[string]Type, mut owned_locals map[string]bool, mut local_types map[string]Type) {
	if branch_owned.len == 0 {
		return
	}
	mut merged_owned := map[string]bool{}
	mut updated_types := map[string]Type{}
	for i, owned in branch_owned {
		owned_types := if i < branch_types.len { branch_types[i] } else { local_types }
		for name, is_owned in owned {
			if !is_owned || !ownership_prescan_branch_key_can_escape(name, owned_locals, local_types) {
				continue
			}
			merged_owned[name] = true
			if typ := owned_types[name] {
				updated_types[name] = typ
			}
		}
	}
	// Keep unchanged types in place. Apply the updates only after every branch
	// has been checked against the original scope.
	owned_locals = merged_owned.move()
	for name, typ in updated_types {
		local_types[name] = typ
	}
}

fn ownership_prescan_branch_key_can_escape(name string, base_owned map[string]bool, base_types map[string]Type) bool {
	if name in base_owned || name in base_types {
		return true
	}
	for base_name, _ in base_owned {
		if ownership_storage_key_is_descendant(name, base_name) {
			return true
		}
	}
	for base_name, _ in base_types {
		if ownership_storage_key_is_descendant(name, base_name) {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) ownership_prescan_return_aggregate_literal_descendants(fn_name string, slot_idx int, base_suffix string, expr_id flat.NodeId, param_names []string, mut owned_locals map[string]bool, mut local_types map[string]Type) bool {
	if fn_name == '' || slot_idx < 0 || !tc.valid_node_id(expr_id) {
		return false
	}
	id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .prefix && node.op == .amp && node.children_count == 1 {
		child_id := tc.ownership_unwrap_expr(tc.a.child(&node, 0))
		if tc.valid_node_id(child_id)
			&& tc.a.nodes[int(child_id)].kind in [.struct_init, .array_literal, .array_init, .map_init] {
			// Heap storage for the aggregate header does not extend its fields' loans.
			return tc.ownership_prescan_return_aggregate_literal_descendants(fn_name, slot_idx, base_suffix, child_id, param_names, mut owned_locals, mut local_types)
		}
	}
	match node.kind {
		.array_literal {
			mut marked := false
			for i in 0 .. node.children_count {
				elem_id := tc.a.child(&node, i)
				suffix := '${base_suffix}[${i}]'
				if tc.ownership_prescan_return_aggregate_literal_descendants(fn_name, slot_idx, suffix, elem_id, param_names, mut owned_locals, mut local_types)
					|| tc.ownership_prescan_add_return_param_descendant_from_expr(fn_name, slot_idx, suffix, elem_id, param_names, local_types)
					|| tc.ownership_prescan_add_return_descendant_from_expr(fn_name, slot_idx, suffix, elem_id, mut owned_locals, mut local_types) {
					marked = true
				}
			}
			return marked
		}
		.array_init {
			mut marked := false
			mut elem_idx := 0
			for i in 0 .. node.children_count {
				child_id := tc.a.child(&node, i)
				child := tc.a.nodes[int(child_id)]
				if child.kind == .field_init {
					if child.value == 'init' && child.children_count > 0 {
						init_id := tc.a.child(&child, 0)
						suffix := '${base_suffix}[*]'
						if tc.ownership_prescan_return_aggregate_literal_descendants(fn_name, slot_idx, suffix, init_id, param_names, mut owned_locals, mut local_types)
							|| tc.ownership_prescan_add_return_param_descendant_from_expr(fn_name, slot_idx, suffix, init_id, param_names, local_types)
							|| tc.ownership_prescan_add_return_descendant_from_expr(fn_name, slot_idx, suffix, init_id, mut owned_locals, mut local_types) {
							marked = true
						}
					}
					continue
				}
				suffix := '${base_suffix}[${elem_idx}]'
				if tc.ownership_prescan_return_aggregate_literal_descendants(fn_name, slot_idx, suffix, child_id, param_names, mut owned_locals, mut local_types)
					|| tc.ownership_prescan_add_return_param_descendant_from_expr(fn_name, slot_idx, suffix, child_id, param_names, local_types)
					|| tc.ownership_prescan_add_return_descendant_from_expr(fn_name, slot_idx, suffix, child_id, mut owned_locals, mut local_types) {
					marked = true
				}
				elem_idx++
			}
			return marked
		}
		.map_init {
			mut marked := false
			for i := 0; i < node.children_count; i += 2 {
				key_id := tc.a.child(&node, i)
				key_suffix := ownership_map_key_storage_suffix(base_suffix)
				if tc.ownership_prescan_return_aggregate_literal_descendants(fn_name, slot_idx, key_suffix, key_id, param_names, mut owned_locals, mut local_types)
					|| tc.ownership_prescan_add_return_param_descendant_from_expr(fn_name, slot_idx, key_suffix, key_id, param_names, local_types)
					|| tc.ownership_prescan_add_return_descendant_from_expr(fn_name, slot_idx, key_suffix, key_id, mut owned_locals, mut local_types) {
					marked = true
				} else {
					key_owned := tc.ownership_prescan_expr_for_owned_calls(key_id, mut owned_locals, mut local_types)
					if key_owned {
						tc.ownership_prescan_consume_local(key_id, mut owned_locals)
					}
				}
				if i + 1 >= node.children_count {
					break
				}
				key_part := tc.ownership_index_key_part(key_id)
				if key_part.len == 0 {
					value_id := tc.a.child(&node, i + 1)
					value_owned := tc.ownership_prescan_expr_for_owned_calls(value_id, mut owned_locals, mut local_types)
					if value_owned {
						tc.ownership_prescan_consume_local(value_id, mut owned_locals)
					}
					continue
				}
				value_id := tc.a.child(&node, i + 1)
				suffix := '${base_suffix}[${key_part}]'
				if tc.ownership_prescan_return_aggregate_literal_descendants(fn_name, slot_idx, suffix, value_id, param_names, mut owned_locals, mut local_types)
					|| tc.ownership_prescan_add_return_param_descendant_from_expr(fn_name, slot_idx, suffix, value_id, param_names, local_types)
					|| tc.ownership_prescan_add_return_descendant_from_expr(fn_name, slot_idx, suffix, value_id, mut owned_locals, mut local_types) {
					marked = true
				}
			}
			return marked
		}
		.struct_init {
			init_type := tc.parse_type(node.source_value_id())
			fields := if init_type is Struct {
				tc.structs[init_type.source_type_id()] or { []StructField{} }
			} else {
				[]StructField{}
			}
			mut marked := false
			mut explicit_fields := map[string]bool{}
			for i in 0 .. node.children_count {
				field := tc.a.child_node(&node, i)
				if field.kind != .field_init || field.children_count == 0 {
					continue
				}
				mut field_name := field.value
				if field_name.len == 0 && i < fields.len {
					field_name = fields[i].name
				}
				if field_name.len == 0 {
					continue
				}
				explicit_fields[field_name] = true
				// A copy of a field that owns no storage and has no reference, such as a
				// struct of numbers, shares nothing with a parameter.
				if init_type is Struct {
					if field_type_name := tc.struct_field_type_name(init_type.source_type_id(),
						field_name)
					{
						field_type := tc.parse_type(field_type_name)
						mut seen := map[u32]bool{}
						if !tc.ownership_type_requires_destruction(field_type)
							&& tc.ownership_copy_has_independent_storage(field_type, mut seen) {
							continue
						}
					}
				}
				value_id := tc.a.child(field, 0)
				suffix := '${base_suffix}.${field_name}'
				if tc.ownership_prescan_return_aggregate_literal_descendants(fn_name, slot_idx, suffix, value_id, param_names, mut owned_locals, mut local_types)
					|| tc.ownership_prescan_add_return_param_descendant_from_expr(fn_name, slot_idx, suffix, value_id, param_names, local_types)
					|| tc.ownership_prescan_add_return_descendant_from_expr(fn_name, slot_idx, suffix, value_id, mut owned_locals, mut local_types) {
					marked = true
				}
			}
			if init_type is Struct {
				if decl := tc.ownership_struct_decl_node(init_type.source_type_id()) {
					for i in 0 .. decl.children_count {
						field := tc.a.child_node(decl, i)
						if field.kind != .field_decl || field.children_count == 0
							|| field.value.len == 0 || field.value in explicit_fields {
							continue
						}
						default_id := tc.a.child(field, 0)
						suffix := '${base_suffix}.${field.value}'
						if tc.ownership_prescan_return_aggregate_literal_descendants(fn_name, slot_idx, suffix, default_id, param_names, mut owned_locals, mut local_types)
							|| tc.ownership_prescan_add_return_param_descendant_from_expr(fn_name, slot_idx, suffix, default_id, param_names, local_types)
							|| tc.ownership_prescan_add_return_descendant_from_expr(fn_name, slot_idx, suffix, default_id, mut owned_locals, mut local_types) {
							marked = true
						}
					}
				}
			}
			return marked
		}
		else {}
	}

	return false
}

// ownership_prescan_owned_local_string_field reports a string field of an owned local, such as
// `name.schema` of `name := new_ident(n)`, in the return `ret`. The caller owns the field.
fn (mut tc TypeChecker) ownership_prescan_owned_local_string_field(fn_name string, id flat.NodeId, ret flat.Node, param_names []string, owned_locals map[string]bool, local_types map[string]Type) bool {
	if !tc.autofree_mode || !tc.valid_node_id(id) { return false }
	node := tc.a.node(id)
	if node.kind != .selector || node.children_count != 1 { return false }
	base := tc.a.child_node(node, 0)
	if base.kind != .ident || base.value in param_names || base.value !in owned_locals {
		return false
	}
	base_type := unalias_type(local_types[base.value] or { return false })
	// A struct with its own `free()` keeps its fields, and `return p, p.name` gives the
	// caller the field inside the struct, not a string of its own.
	if base_type !is Struct || tc.ownership_type_requires_drop(base_type)
		|| tc.ownership_local_shares_fields(fn_name, base.value) {
		return false
	}
	return_type := tc.fn_ret_types[fn_name] or { return false }
	if tc.ownership_return_keeps_local(base.value, base_type.source_type_id(), ret, return_type) {
		return false
	}
	field_type := tc.struct_field_type(base_type.source_type_id(), node.value) or { return false }
	return unalias_type(field_type) is String
}

// ownership_fn_body returns the declaration of `fn_name`, or its fn literal or lambda.
fn (tc &TypeChecker) ownership_fn_body(fn_name string) ?flat.Node {
	return tc.ownership_fn_literal_node(fn_name) or {
		decl := tc.visible_mutation_fn_decl(fn_name, tc.cur_module) or { return none }
		*tc.a.node(flat.NodeId(decl.idx))
	}
}

// ownership_local_shares_fields reports whether the struct local `name` of `fn_name` can share
// fields with another value: a struct update, such as `x := Two{...b.t, a: s}`, copies the fields
// that it does not set, so freeing the fields of `x` would free those of `b.t`. The same holds
// for a local that an update reads, such as `y` in `Two{...y}`, for a value that `x, y := s, b.t`
// copies, for a generic value that can store its operand, and for a copy of any.
fn (tc &TypeChecker) ownership_local_shares_fields(fn_name string, name string) bool {
	body := tc.ownership_fn_body(fn_name) or { return true }
	mut seen := map[string]bool{}
	return tc.ownership_name_shares_fields(body, body, name, mut seen)
}

// ownership_name_shares_fields reports whether `node`, a part of the function `body`, makes the
// local `name` share fields (see ownership_local_shares_fields).
fn (tc &TypeChecker) ownership_name_shares_fields(body flat.Node, node flat.Node, name string, mut seen map[string]bool) bool {
	seen[name] = true
	if node.kind == .assoc && node.children_count > 0
		&& tc.ownership_expr_mentions_name(tc.a.child(&node, 0), name) {
		return true
	}
	if node.kind in [.decl_assign, .assign, .selector_assign, .index_assign] {
		// `a, b := f()` has one value, after the first name.
		is_multi := node.children_count > 2 && node.children_count % 2 == 0
		for i := 0; i < node.children_count; i += 2 {
			if !tc.ownership_expr_mentions_name(tc.a.child(&node, i), name) { continue }
			for j := 1; j < node.children_count; j += 2 {
				value_id := tc.ownership_unwrap_expr(tc.a.child(&node, j))
				if !tc.valid_node_id(value_id) { continue }
				if (is_multi && tc.a.node(value_id).kind in [.selector, .index])
					|| tc.ownership_value_shares_fields(body, *tc.a.node(value_id), mut seen) {
					return true
				}
			}
		}
	}
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		if tc.valid_node_id(child_id)
			&& tc.ownership_name_shares_fields(body, *tc.a.node(child_id), name, mut seen) {
			return true
		}
	}
	return false
}

// ownership_value_shares_fields reports whether `value`, which a local of `body` is assigned, has
// a struct update of storage with another owner, a generic value that can store its operand, or a
// local that shares fields. The result of a call, such as `...mk()`, has no other owner.
fn (tc &TypeChecker) ownership_value_shares_fields(body flat.Node, value flat.Node, mut seen map[string]bool) bool {
	if value.kind == .assoc && value.children_count > 0 {
		base_id := tc.ownership_unwrap_expr(tc.a.child(&value, 0))
		if !tc.valid_node_id(base_id) || tc.a.node(base_id).kind != .call { return true }
	}
	if tc.ownership_generic_value_can_store_operand(value) { return true }
	if value.kind == .ident && value.value !in seen
		&& tc.ownership_name_shares_fields(body, body, value.value, mut seen) {
		return true
	}
	for i in 0 .. value.children_count {
		child_id := tc.a.child(&value, i)
		if tc.valid_node_id(child_id)
			&& tc.ownership_value_shares_fields(body, *tc.a.node(child_id), mut seen) {
			return true
		}
	}
	return false
}

// ownership_generic_value_can_store_operand reports whether `value` is a generic call or struct
// literal, such as `mk[Two](b.t)` or `Box[Two]{b.t}`, with an operand that has another owner. The
// value can hold the operand itself, not a copy.
fn (tc &TypeChecker) ownership_generic_value_can_store_operand(value flat.Node) bool {
	if value.kind == .struct_init {
		type_id := value.source_value_id()
		base_id := ownership_generic_base_type_name(type_id)
		if base_id == type_id && type_id !in tc.struct_generic_params
			&& tc.qualify_type_name(type_id) !in tc.struct_generic_params {
			return false
		}
		for i in 0 .. value.children_count {
			field := tc.a.child_node(&value, i)
			if field.kind == .field_init && field.children_count > 0
				&& tc.ownership_reads_named_storage(tc.a.child(field, 0)) {
				return true
			}
		}
		return false
	}
	if value.kind != .call || value.children_count < 2 { return false }
	callee := tc.a.child_node(&value, 0)
	is_generic := match callee.kind {
		.index {
			true
		}
		.ident {
			tc.fn_has_generic_params(callee.value)
				|| tc.fn_has_generic_params(tc.qualify_fn_name(callee.value))
		}
		.selector {
			base := tc.a.child_node(callee, 0)
			module_name := tc.resolve_import_alias(base.value) or { base.value }
			tc.fn_has_generic_params('${module_name}.${callee.value}')
		}
		else {
			false
		}
	}
	if !is_generic { return false }
	for i in 1 .. value.children_count {
		if tc.ownership_reads_named_storage(tc.a.child(&value, i)) { return true }
	}
	return false
}

// ownership_reads_named_storage reports whether `id` is a variable, a field or an element.
fn (tc &TypeChecker) ownership_reads_named_storage(id flat.NodeId) bool {
	value_id := tc.ownership_unwrap_expr(id)
	return tc.valid_node_id(value_id) && tc.a.node(value_id).kind in [.ident, .selector, .index]
}

// ownership_local_field_is_inherited reports whether the field `field` of the local `name` is
// still the one of a value with another owner: `x := Two{...b.t, a: s}` does not set `x.b`, and
// `x, y := s, b.t` copies each field of `y`.
fn (tc &TypeChecker) ownership_local_field_is_inherited(node flat.Node, name string, field string) bool {
	if node.kind in [.decl_assign, .assign]
		&& node.children_count % 2 == 0 {
		for i := 0; i + 1 < node.children_count; i += 2 {
			lhs := tc.a.child_node(&node, i)
			value_id := tc.ownership_unwrap_expr(tc.a.child(&node, i + 1))
			if lhs.kind != .ident || lhs.value != name || !tc.valid_node_id(value_id) { continue }
			value := tc.a.node(value_id)
			if node.children_count > 2 && value.kind in [.selector, .index] { return true }
			if value.kind != .assoc || value.children_count == 0 { continue }
			base_id := tc.ownership_unwrap_expr(tc.a.child(value, 0))
			if !tc.valid_node_id(base_id) || tc.a.node(base_id).kind !in [.selector, .index] {
				continue
			}
			mut is_set := false
			for j in 1 .. value.children_count {
				if tc.a.child_node(value, j).value == field { is_set = true }
			}
			if !is_set { return true }
		}
	}
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		if tc.valid_node_id(child_id)
			&& tc.ownership_local_field_is_inherited(*tc.a.node(child_id), name, field) {
			return true
		}
	}
	return false
}

// ownership_return_clones_inherited_field reports whether the returned string field `expr_id` of
// the local `base_name` belongs to another value too, so that the caller needs a copy.
fn (mut tc TypeChecker) ownership_return_clones_inherited_field(base_name string, expr_id flat.NodeId) bool {
	field_id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(field_id) { return false }
	field_node := tc.a.node(field_id)
	if field_node.kind != .selector || field_node.children_count != 1
		|| tc.a.child_node(field_node, 0).kind != .ident
		|| unalias_type(tc.resolve_type(field_id)) !is String {
		return false
	}
	body := tc.ownership_fn_body(tc.ownership.cur_fn) or { return false }
	return tc.ownership_local_field_is_inherited(body, base_name, field_node.value)
}

// ownership_return_keeps_local reports whether a slot of the return `ret` can keep memory of the
// struct local `base_name` in another form than a string field (`x.name`), such as `x.items`,
// `x.one.name`, `Two{...x.two}` or `if c { x.name } else { 'm' }`. The local moves to the caller
// then: freeing it would free that memory too.
fn (tc &TypeChecker) ownership_return_keeps_local(base_name string, type_id u32, ret flat.Node, return_type Type) bool {
	payload := unalias_type(unwrap_option_or_result(unalias_type(return_type)))
	for i in 0 .. ret.children_count {
		slot_id := tc.a.child(&ret, i)
		if !tc.ownership_expr_mentions_name(slot_id, base_name)
			|| tc.ownership_expr_is_local_string_field(slot_id, base_name, type_id) {
			continue
		}
		slot_type := if payload is MultiReturn && ret.children_count == payload.types.len {
			payload.types[i]
		} else if ret.children_count == 1 {
			payload
		} else {
			return true
		}
		// A number, such as `x.name.len`, has no memory to keep.
		if returned_value_is_scalar_copy(slot_type) { continue }
		if slot_type !is String { return true }
		// `x.name.clone()` and `x.name + s` are new strings.
		slot := tc.a.node(tc.ownership_unwrap_expr(slot_id))
		is_concat := slot.kind == .infix && slot.op == .plus
		if !is_concat
			&& !tc.ownership_expr_is_local_string_field(tc.ownership_clone_receiver_id(slot_id), base_name, type_id) {
			return true
		}
	}
	return false
}

// ownership_expr_is_local_string_field reports whether `id` is a string field of the struct
// local `base_name`, such as `x.name`.
fn (tc &TypeChecker) ownership_expr_is_local_string_field(id flat.NodeId, base_name string, type_id u32) bool {
	field_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(field_id) { return false }
	node := tc.a.node(field_id)
	if node.kind != .selector || node.children_count != 1 { return false }
	base := tc.a.child_node(node, 0)
	if base.kind != .ident || base.value != base_name { return false }
	field_type := tc.struct_field_type(type_id, node.value) or { return false }
	return unalias_type(field_type) is String
}

// ownership_expr_mentions_local_field reports whether `id` can read `x.field` of the local
// `x`, either as that selector or through the whole `x`.
fn (tc &TypeChecker) ownership_expr_mentions_local_field(id flat.NodeId, base_name string, field string) bool {
	if !tc.valid_node_id(id) { return false }
	node := tc.a.node(id)
	if node.kind in [.ident, .param] && node.value == base_name { return true }
	if node.kind == .selector && node.children_count == 1 && node.value != field {
		base := tc.a.child_node(node, 0)
		if base.kind == .ident && base.value == base_name { return false }
	}
	for i in 0 .. node.children_count {
		if tc.ownership_expr_mentions_local_field(tc.a.child(node, i), base_name, field) {
			return true
		}
	}
	return false
}

// ownership_return_shares_local_field reports whether the returned string field `expr_id` of a
// local that moves to the caller can be in another slot of the return `return_id` too, as in
// `return x.name, x.name, x.one.s` or `return x.name, if c { x.name } else { 'm' }`. The slot
// needs a copy then: another return of the function can make the caller free each slot.
fn (mut tc TypeChecker) ownership_return_shares_local_field(base_name string, expr_id flat.NodeId, return_id flat.NodeId) bool {
	field_id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(field_id) || !tc.valid_node_id(return_id) { return false }
	field_node := tc.a.node(field_id)
	if field_node.kind != .selector || field_node.children_count != 1 { return false }
	base_type := unalias_type(tc.resolve_type(tc.a.child(field_node, 0)))
	if base_type !is Struct || tc.ownership_type_requires_drop(base_type)
		|| !tc.ownership_expr_is_local_string_field(field_id, base_name, base_type.source_type_id())
		|| tc.ownership_local_shares_fields(tc.ownership.cur_fn, base_name) {
		return false
	}
	ret := tc.a.node(return_id)
	if !tc.ownership_return_keeps_local(base_name, base_type.source_type_id(), *ret, tc.fn_context.return_type) {
		return false
	}
	for i in 0 .. ret.children_count {
		slot_id := tc.a.child(ret, i)
		if slot_id != expr_id
			&& tc.ownership_expr_mentions_local_field(slot_id, base_name, field_node.value) {
			return true
		}
	}
	return false
}

// ownership_return_copies_local_fields reports whether the struct local of the returned
// field `expr_id` has a field to free that the return `return_id` does not give, such as
// `name.catalog` for `return name.schema, name.entity`, or gives more than once, such as
// `return name.schema, name.schema`. One move of the local cannot give two slots their own
// strings, so each slot is a copy then.
fn (mut tc TypeChecker) ownership_return_copies_local_fields(base_name string, expr_id flat.NodeId, return_id flat.NodeId) bool {
	field_id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(field_id) || !tc.valid_node_id(return_id) {
		return false
	}
	field_node := tc.a.node(field_id)
	if field_node.kind != .selector || field_node.children_count != 1 {
		return false
	}
	base_type := unalias_type(tc.resolve_type(tc.a.child(field_node, 0)))
	if tc.a.child_node(field_node, 0).kind != .ident || base_type !is Struct
		|| tc.ownership_type_requires_drop(base_type)
		|| tc.ownership_local_shares_fields(tc.ownership.cur_fn, base_name) {
		return false
	}
	ret := tc.a.node(return_id)
	if tc.ownership_return_keeps_local(base_name, base_type.source_type_id(), *ret, tc.fn_context.return_type) {
		return false
	}
	mut returned := []string{}
	for i in 0 .. ret.children_count {
		returned << tc.ownership_expr_ident_name(tc.a.child(ret, i))
	}
	for field in tc.struct_fields_for_type(base_type.source_type_id()) {
		field_name := '${base_name}.${field.name}'
		if returned.count(it == field_name) != 1
			&& tc.ownership_type_requires_destruction(field.typ) {
			return true
		}
	}
	return false
}

// ownership_return_repeats_owned_string reports whether slot `idx` of the return `ret` gives a
// string that another slot gives too, in a function whose caller frees the slot: the second `y`
// of `return y, y`, or the `y` of `return y, z` after `z := y`.
fn (mut tc TypeChecker) ownership_return_repeats_owned_string(ret flat.Node, idx int) bool {
	if !tc.autofree_mode || ret.children_count < 2 { return false }
	name := tc.ownership_returned_ident(ret, idx)
	if name.len == 0 || unalias_type(tc.resolve_type(tc.a.child(&ret, idx))) !is String {
		return false
	}
	st := tc.ownership_state()
	if idx !in (st.ownership_fn_return_slots[st.cur_fn] or { []int{} }) { return false }
	for i in 0 .. idx {
		if tc.ownership_returned_ident(ret, i) == name { return true }
	}
	// An assignment moved the string to another local, which can be in another slot.
	mut owner := name
	for _ in 0 .. st.moved_vars.len {
		owner = (st.moved_vars[owner] or { return false }).moved_to
		if owner == name { return false }
		for i in 0 .. ret.children_count {
			if i != idx && tc.ownership_returned_ident(ret, i) == owner { return true }
		}
	}
	return false
}

// ownership_returned_ident returns the variable that slot `idx` of the return `ret` gives, or ''.
fn (tc &TypeChecker) ownership_returned_ident(ret flat.Node, idx int) string {
	id := tc.ownership_unwrap_expr(tc.a.child(&ret, idx))
	if !tc.valid_node_id(id) { return '' }
	node := tc.a.node(id)
	return if node.kind == .ident { node.value } else { '' }
}

fn (mut tc TypeChecker) ownership_prescan_add_return_owned_descendants_from_expr(fn_name string, slot_idx int, expr_id flat.NodeId, mut owned_locals map[string]bool, local_types map[string]Type) bool {
	if fn_name == '' || slot_idx < 0 || !tc.valid_node_id(expr_id) {
		return false
	}
	source_name := tc.ownership_expr_ident_name(expr_id)
	if source_name.len == 0 {
		return false
	}
	mut marked := false
	for source in ownership_prescan_owned_descendant_names(source_name, owned_locals) {
		source_suffix := source[source_name.len..]
		type_name_id := (local_types[source] or { tc.resolve_type(expr_id) }).source_type_id()
		tc.ownership_add_fn_return_descendant(fn_name, slot_idx, source_suffix, type_name_id)
		owned_locals.delete(source)
		marked = true
	}
	return marked
}

// Preserve the declared leaf type: storing a string in ?string or an alias does
// not use the same copy rule as storing it in a string field. Unsupported paths
// keep their conservative parameter-alias summary.
fn (tc &TypeChecker) ownership_autofree_storage_type(typ Type, suffix string) ?Type {
	if suffix.len == 0 { return typ }
	clean := unalias_type(typ)
	if suffix.starts_with('.') {
		if clean !is Struct { return none }
		field, rest := ownership_split_first_field_suffix(suffix)
		field_type := tc.struct_field_type(clean.source_type_id(), field) or { return none }
		return tc.ownership_autofree_storage_type(field_type, rest)
	}
	index, rest := ownership_split_first_index_suffix(suffix)
	if index.len == 0 { return none }
	match clean {
		Array { return tc.ownership_autofree_storage_type(clean.elem_type, rest) }
		ArrayFixed { return tc.ownership_autofree_storage_type(clean.elem_type, rest) }
		Map { return tc.ownership_autofree_storage_type(clean.value_type, rest) }
		else { return none }
	}
}

fn (mut tc TypeChecker) ownership_prescan_add_return_param_descendant_from_expr(fn_name string, slot_idx int, target_suffix string, expr_id flat.NodeId, param_names []string, local_types map[string]Type) bool {
	if fn_name == '' || slot_idx < 0 || target_suffix == '' {
		return false
	}
	source_name := tc.ownership_expr_ident_name(expr_id)
	if source_name.len == 0 {
		call_id := tc.ownership_unwrap_expr(expr_id)
		if !tc.valid_node_id(call_id) {
			return false
		}
		node := tc.a.nodes[int(call_id)]
		if node.kind != .call {
			return false
		}
		info := tc.ownership_prescan_call_info(node, local_types) or { return false }
		mut descs := (tc.ownership_state().ownership_fn_return_param_descs[info.name] or {
			[]OwnershipReturnParamDescendant{}
		}).clone()
		param_slots := tc.ownership_state().ownership_fn_return_params[info.name] or {
			[]OwnershipReturnParamSlot{}
		}
		for param_slot in param_slots {
			descs << OwnershipReturnParamDescendant{
				param_idx: param_slot.param_idx
				slot_idx:  param_slot.slot_idx
				via:       [info.name]
			}
		}
		if param_slots.len == 0 {
			for param_idx in tc.ownership_state().ownership_fn_returns_param[info.name] {
				descs << OwnershipReturnParamDescendant{
					param_idx: param_idx
					via:       [info.name]
				}
			}
		}
		is_multi_return := if ret := tc.fn_ret_types[info.name] {
			ret is MultiReturn
		} else {
			false
		}
		mut marked := false
		for desc in descs {
			slot_suffix := if is_multi_return { '[${desc.slot_idx}]' } else { '' }
			cycle := fn_name in desc.via
			// Embed the callee's result aliases beneath this aggregate field or element.
			// Recursive wrappers retain the container loan without growing its path.
			if tc.ownership_prescan_add_return_param_descendant_from_call_arg(fn_name, node, info,
				OwnershipReturnParamDescendant{
					...desc
					target_suffix:    if cycle {
						target_suffix
					} else {
						target_suffix + slot_suffix + desc.target_suffix
					}
					source_is_prefix: desc.source_is_prefix || cycle
				}, slot_idx, param_names) {
				marked = true
			}
		}
		return marked
	}
	for pi, pname in param_names {
		if source_name == pname {
			param_type := local_types[pname] or { Type(Unknown{}) }
			target_type := tc.ownership_prescan_return_target_type(fn_name, slot_idx, target_suffix)
			if semantic_types_equal(param_type, target_type)
				&& tc.ownership_autofree_copies_parameter_storage(fn_name, pi, expr_id, param_type) {
				tc.ownership_add_fn_return_descendant(fn_name, slot_idx, target_suffix,
					param_type.source_type_id())
				return true
			}
			tc.ownership_add_fn_return_param_descendant(fn_name, pi, slot_idx, '', target_suffix,
				false, [fn_name])
			return true
		}
		if ownership_storage_key_is_descendant(source_name, pname) {
			// Like the parameter itself, autofree copies a field or an element of a
			// by-value parameter that an aggregate literal stores, such as
			// `T{typ: p.typ}`. The result then owns the copy.
			if field_type := tc.ownership_param_projection_type(expr_id, pname, local_types[pname] or {
				Type(Unknown{})
			})
			{
				target_type := tc.ownership_prescan_return_target_type(fn_name, slot_idx,
					target_suffix)
				if semantic_types_equal(field_type, target_type)
					&& tc.ownership_autofree_copies_parameter_storage(fn_name, pi, expr_id, field_type) {
					tc.ownership_add_fn_return_descendant(fn_name, slot_idx, target_suffix,
						field_type.source_type_id())
					return true
				}
			}
			tc.ownership_add_fn_return_param_descendant(fn_name, pi, slot_idx, source_name[pname.len..],
				target_suffix, false, [fn_name])
			return true
		}
	}
	return false
}

// ownership_prescan_return_target_type is the type of the storage at `target_suffix`
// of the result `slot_idx` of `fn_name`.
fn (tc &TypeChecker) ownership_prescan_return_target_type(fn_name string, slot_idx int, target_suffix string) Type {
	mut return_type := tc.fn_ret_types[fn_name] or { Type(Unknown{}) }
	if return_type is MultiReturn {
		return_type = if slot_idx < return_type.types.len {
			return_type.types[slot_idx]
		} else {
			Type(Unknown{})
		}
	}
	return tc.ownership_autofree_storage_type(return_type, target_suffix) or { Type(Unknown{}) }
}

fn (mut tc TypeChecker) ownership_prescan_add_return_descendant_from_expr(fn_name string, slot_idx int, suffix string, expr_id flat.NodeId, mut owned_locals map[string]bool, mut local_types map[string]Type) bool {
	if fn_name == '' || slot_idx < 0 || suffix == '' || !tc.valid_node_id(expr_id) {
		return false
	}
	expr_owned := tc.ownership_prescan_expr_for_owned_calls(expr_id, mut owned_locals, mut local_types)
	source_name := tc.ownership_expr_ident_name(expr_id)
	mut marked := false
	if source_name.len > 0 {
		for source in ownership_prescan_owned_descendant_names(source_name, owned_locals) {
			source_suffix := source[source_name.len..]
			type_name_id := (local_types[source] or { tc.resolve_type(expr_id) }).source_type_id()
			tc.ownership_add_fn_return_descendant(fn_name, slot_idx, suffix + source_suffix, type_name_id)
			owned_locals.delete(source)
			marked = true
		}
	}
	if expr_owned {
		type_name_id := if source_name.len > 0 {
			(local_types[source_name] or { tc.resolve_type(expr_id) }).source_type_id()
		} else {
			tc.resolve_type(expr_id).source_type_id()
		}
		tc.ownership_prescan_consume_local(expr_id, mut owned_locals)
		tc.ownership_add_fn_return_descendant(fn_name, slot_idx, suffix, type_name_id)
		marked = true
	}
	return marked
}

fn (mut tc TypeChecker) ownership_prescan_param_aggregate_literal_descendants(fn_name string, param_idx int, base_suffix string, expr_id flat.NodeId, mut owned_locals map[string]bool, mut local_types map[string]Type) bool {
	if fn_name == '' || param_idx < 0 || !tc.valid_node_id(expr_id) {
		return false
	}
	id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.array_literal {
			mut marked := false
			for i in 0 .. node.children_count {
				elem_id := tc.a.child(&node, i)
				suffix := '${base_suffix}[${i}]'
				if tc.ownership_prescan_param_aggregate_literal_descendants(fn_name, param_idx, suffix, elem_id, mut owned_locals, mut local_types)
					|| tc.ownership_prescan_add_param_descendant_from_expr(fn_name, param_idx, suffix, elem_id, mut owned_locals, mut local_types) {
					marked = true
				}
			}
			return marked
		}
		.array_init {
			mut marked := false
			mut elem_idx := 0
			for i in 0 .. node.children_count {
				child_id := tc.a.child(&node, i)
				child := tc.a.nodes[int(child_id)]
				if child.kind == .field_init {
					if child.value == 'init' && child.children_count > 0 {
						init_id := tc.a.child(&child, 0)
						suffix := '${base_suffix}[*]'
						if tc.ownership_prescan_param_aggregate_literal_descendants(fn_name, param_idx, suffix, init_id, mut owned_locals, mut local_types)
							|| tc.ownership_prescan_add_param_descendant_from_expr(fn_name, param_idx, suffix, init_id, mut owned_locals, mut local_types) {
							marked = true
						}
					}
					continue
				}
				suffix := '${base_suffix}[${elem_idx}]'
				if tc.ownership_prescan_param_aggregate_literal_descendants(fn_name, param_idx, suffix, child_id, mut owned_locals, mut local_types)
					|| tc.ownership_prescan_add_param_descendant_from_expr(fn_name, param_idx, suffix, child_id, mut owned_locals, mut local_types) {
					marked = true
				}
				elem_idx++
			}
			return marked
		}
		.map_init {
			mut marked := false
			for i := 0; i < node.children_count; i += 2 {
				key_id := tc.a.child(&node, i)
				key_suffix := ownership_map_key_storage_suffix(base_suffix)
				if tc.ownership_prescan_param_aggregate_literal_descendants(fn_name, param_idx, key_suffix, key_id, mut owned_locals, mut local_types)
					|| tc.ownership_prescan_add_param_descendant_from_expr(fn_name, param_idx, key_suffix, key_id, mut owned_locals, mut local_types) {
					marked = true
				} else {
					key_owned := tc.ownership_prescan_expr_for_owned_calls(key_id, mut owned_locals, mut local_types)
					if key_owned {
						tc.ownership_prescan_consume_local(key_id, mut owned_locals)
					}
				}
				if i + 1 >= node.children_count {
					break
				}
				key_part := tc.ownership_index_key_part(key_id)
				value_id := tc.a.child(&node, i + 1)
				if key_part.len == 0 {
					value_owned := tc.ownership_prescan_expr_for_owned_calls(value_id, mut owned_locals, mut local_types)
					if value_owned {
						tc.ownership_prescan_consume_local(value_id, mut owned_locals)
					}
					continue
				}
				suffix := '${base_suffix}[${key_part}]'
				if tc.ownership_prescan_param_aggregate_literal_descendants(fn_name, param_idx, suffix, value_id, mut owned_locals, mut local_types)
					|| tc.ownership_prescan_add_param_descendant_from_expr(fn_name, param_idx, suffix, value_id, mut owned_locals, mut local_types) {
					marked = true
				}
			}
			return marked
		}
		.struct_init {
			init_type := tc.parse_type(node.source_value_id())
			fields := if init_type is Struct {
				tc.structs[init_type.source_type_id()] or { []StructField{} }
			} else {
				[]StructField{}
			}
			mut marked := false
			mut explicit_fields := map[string]bool{}
			for i in 0 .. node.children_count {
				field := tc.a.child_node(&node, i)
				if field.kind != .field_init || field.children_count == 0 {
					continue
				}
				mut field_name := field.value
				if field_name.len == 0 && i < fields.len {
					field_name = fields[i].name
				}
				if field_name.len == 0 {
					continue
				}
				explicit_fields[field_name] = true
				value_id := tc.a.child(field, 0)
				suffix := '${base_suffix}.${field_name}'
				if tc.ownership_prescan_param_aggregate_literal_descendants(fn_name, param_idx, suffix, value_id, mut owned_locals, mut local_types)
					|| tc.ownership_prescan_add_param_descendant_from_expr(fn_name, param_idx, suffix, value_id, mut owned_locals, mut local_types) {
					marked = true
				}
			}
			if init_type is Struct {
				if decl := tc.ownership_struct_decl_node(init_type.source_type_id()) {
					for i in 0 .. decl.children_count {
						field := tc.a.child_node(decl, i)
						if field.kind != .field_decl || field.children_count == 0
							|| field.value.len == 0 || field.value in explicit_fields {
							continue
						}
						default_id := tc.a.child(field, 0)
						suffix := '${base_suffix}.${field.value}'
						if tc.ownership_prescan_param_aggregate_literal_descendants(fn_name, param_idx, suffix, default_id, mut owned_locals, mut local_types)
							|| tc.ownership_prescan_add_param_descendant_from_expr(fn_name, param_idx, suffix, default_id, mut owned_locals, mut local_types) {
							marked = true
						}
					}
				}
			}
			return marked
		}
		else {}
	}

	return false
}

fn (mut tc TypeChecker) ownership_prescan_add_param_descendant_from_expr(fn_name string, param_idx int, suffix string, expr_id flat.NodeId, mut owned_locals map[string]bool, mut local_types map[string]Type) bool {
	if fn_name == '' || param_idx < 0 || suffix == '' || !tc.valid_node_id(expr_id) {
		return false
	}
	expr_owned := tc.ownership_prescan_expr_for_owned_calls(expr_id, mut owned_locals, mut local_types)
	source_name := tc.ownership_expr_ident_name(expr_id)
	mut marked := false
	if source_name.len > 0 {
		for source in ownership_prescan_owned_descendant_names(source_name, owned_locals) {
			source_suffix := source[source_name.len..]
			type_name_id := (local_types[source] or { tc.resolve_type(expr_id) }).source_type_id()
			tc.ownership_add_fn_param_descendant(fn_name, param_idx, suffix + source_suffix, type_name_id)
			owned_locals.delete(source)
			marked = true
		}
	}
	if expr_owned {
		type_name_id := if source_name.len > 0 {
			(local_types[source_name] or { tc.resolve_type(expr_id) }).source_type_id()
		} else {
			tc.resolve_type(expr_id).source_type_id()
		}
		tc.ownership_prescan_consume_local(expr_id, mut owned_locals)
		tc.ownership_add_fn_param_descendant(fn_name, param_idx, suffix, type_name_id)
		marked = true
	}
	return marked
}

// Returned mutable array parameters are detached when stored in a value-array
// sum variant. Summarize only this direct parameter path, preserving pointer borrows.
fn (mut tc TypeChecker) ownership_prescan_return_copies_mut_array(fn_name string, expr_id flat.NodeId, param_names []string, local_types map[string]Type) bool {
	target_type := tc.fn_ret_types[fn_name] or { return false }
	success_type := sum_escape_success_type(target_type)
	if unalias_type(success_type) !is SumType { return false }
	mut id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(id) { return false }
	wrapper_type := unalias_type(target_type)
	if wrapper_type is OptionType || wrapper_type is ResultType {
		wrapper := tc.a.node(id)
		if wrapper.kind == .cast_expr && wrapper.children_count == 1
			&& semantic_types_equal(unalias_type(tc.parse_type(wrapper.source_value_id())), wrapper_type) {
			id = tc.ownership_unwrap_expr(tc.a.child(wrapper, 0))
			if !tc.valid_node_id(id) { return false }
		}
	}
	payload := tc.a.node(id)
	if payload.kind == .cast_expr && payload.children_count == 1
		&& semantic_types_equal(unalias_type(tc.parse_type(payload.source_value_id())), unalias_type(success_type)) {
		id = tc.ownership_unwrap_expr(tc.a.child(payload, 0))
		if !tc.valid_node_id(id) { return false }
	}
	node := tc.a.node(id)
	if node.kind != .ident { return false }
	param_idx := param_names.index(node.value)
	if param_idx < 0 || !tc.ownership_call_param_is_mut(fn_name, param_idx) { return false }
	decl := tc.visible_mutation_fn_decl(fn_name, tc.cur_module) or { return false }
	param := tc.visible_mutation_fn_param(decl, param_idx) or { return false }
	if param.value != node.value || !param.is_mut || param.op == .amp { return false }
	param_type := local_types[node.value] or { return false }
	binding_type := unalias_type(param_type)
	if binding_type !is Pointer { return false }
	// The parser adds this ABI pointer for `mut values []T`; an explicit
	// `mut values &[]T` has op.amp and keeps its borrowed pointer identity.
	array_type := unalias_type(binding_type.base_type)
	if semantic_types_equal(array_type, wrapper_type) {
		// The same mutable wrapped value is acquired on return. Its active sum
		// variant is unknown here, so retain aliases if any path can borrow.
		has_array, safe_storage := tc.ownership_wrapped_sum_array_storage(array_type, []u32{}, 0)
		return has_array && safe_storage && tc.ownership_type_requires_destruction(array_type)
	}
	if array_type !is Array { return false }
	_, _, copies := tc.ownership_sum_return_array_paths(&success_type, array_type, []u32{})
	return copies
}

// Recognize only value arrays, wrappers, sums and scalar inactive alternatives.
// A pointer, unsupported payload or cycle keeps the existing return-alias summary.
fn (tc &TypeChecker) ownership_wrapped_sum_array_storage(typ &Type, seen []u32, depth int) (bool, bool) {
	if depth > 64 { return false, false }
	clean := unalias_type(typ)
	match clean {
		Array { return true, true }
		OptionType, ResultType {
			return tc.ownership_wrapped_sum_array_storage(clean.base_type, seen, depth + 1)
		}
		SumType {
			name := clean.source_type_id()
			if name in seen { return false, false }
			mut next_seen := seen.clone()
			next_seen << name
			base := tc.sum_base_name(name)
			variants := tc.sum_types.type_ids(base) or { return false, false }
			if variants.len == 0 { return false, false }
			mut has_array := false
			for raw_variant in variants {
				variant := tc.parse_type(tc.concrete_sum_variant_name(name, raw_variant))
				array_path, safe_storage := tc.ownership_wrapped_sum_array_storage(variant, next_seen, depth + 1)
				if !safe_storage { return false, false }
				has_array = has_array || array_path
			}
			return has_array, true
		}
		Primitive, Char, Rune, ISize, USize, Enum { return false, true }
		else { return false, false }
	}
}

// Preserve both raw path availability and the result of wrapping the selected
// nested sum. Its direct value variant can win over its own deeper pointer path.
fn (tc &TypeChecker) ownership_sum_return_array_paths(typ &Type, array_type &Type, seen []u32) (bool, bool, bool) {
	clean := unalias_type(typ)
	if clean is Array {
		matches := semantic_types_equal(clean, array_type)
		return matches, false, matches
	}
	if clean is Pointer {
		return false, semantic_types_equal(unalias_type(clean.base_type), array_type), false
	}
	if clean !is SumType { return false, false, false }
	name := clean.source_type_id()
	if name in seen || seen.len >= 64 { return false, false, false }
	mut next_seen := seen.clone()
	next_seen << name
	mut value_path := false
	mut pointer_path := false
	mut direct_value := false
	mut direct_pointer := false
	mut first_value_copies := false
	mut first_pointer_copies := false
	base := tc.sum_base_name(name)
	for raw_variant in tc.sum_types.type_ids(base) or { return false, false, false } {
		variant := tc.parse_type(tc.concrete_sum_variant_name(name, raw_variant))
		value, pointer, copies := tc.ownership_sum_return_array_paths(variant, array_type, next_seen)
		variant_type := unalias_type(variant)
		direct_value = direct_value || (value && variant_type is Array)
		direct_pointer = direct_pointer || (pointer && variant_type is Pointer)
		if value && !value_path { first_value_copies = copies }
		if pointer && !pointer_path { first_pointer_copies = copies }
		value_path = value_path || value
		pointer_path = pointer_path || pointer
	}
	// Lowering tries exact direct pointers, then direct compatible values, then
	// recursively searches the raw pointer type before the mutable value fallback.
	copies := if direct_pointer {
		false
	} else if direct_value {
		true
	} else if pointer_path {
		first_pointer_copies
	} else {
		first_value_copies
	}
	return value_path, pointer_path, copies
}

// ownership_expr_is_value_param_range is true for `p.f[a..b]` (a range of an
// array) when p is a parameter passed by value.
fn (mut tc TypeChecker) ownership_expr_is_value_param_range(expr_id flat.NodeId, param_type Type) bool {
	clean_id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.nodes[int(clean_id)]
	if node.kind != .index || node.value != 'range' {
		return false
	}
	// Types are not resolved yet when the returns are scanned, so this only
	// knows a field of a struct parameter (p.f[a..b]).
	clean_param := unalias_type(param_type)
	if clean_param !is Struct || node.children_count == 0 {
		return false
	}
	base := tc.a.child_node(&node, 0)
	if base.kind != .selector {
		return false
	}
	field_type := tc.struct_field_type(clean_param.source_type_id(), base.value) or {
		return false
	}
	return unalias_type(field_type) is Array
}

fn (mut tc TypeChecker) ownership_prescan_return_param_sources(fn_name string, expr_id flat.NodeId, slot_idx int, param_names []string, local_types map[string]Type) {
	// A clone allocates its own storage, so its result is never a projection of
	// the receiver's: `return key.clone()` must not record `key` as a source of
	// the returned value (#34981).
	clone_receiver := tc.ownership_clone_receiver_id(expr_id)
	if tc.valid_node_id(clone_receiver)
		&& tc.ownership_type_requires_destruction(tc.resolve_type(expr_id)) {
		return
	}
	name := tc.ownership_expr_ident_name(expr_id)
	if name.len > 0 {
		for pi, pname in param_names {
			if name == pname && tc.ownership_autofree_returns_string_param_copy(fn_name, pi,
				expr_id, local_types[pname] or { Type(void_) }) {
				tc.ownership_state().mark_fn_return_owned(fn_name)
				tc.ownership_add_fn_return_slot(fn_name, slot_idx)
				return
			}
			if name == pname && tc.ownership_autofree_returns_mixed_param_copy(fn_name, pi,
				expr_id, local_types[pname] or { Type(void_) }) {
				tc.ownership_state().mark_fn_return_owned(fn_name)
				tc.ownership_add_fn_return_slot(fn_name, slot_idx)
				return
			}
			if name == pname && tc.ownership_autofree_returns_mut_array_param_copy(fn_name, pi,
				local_types[pname] or { Type(void_) }, local_types) {
				tc.ownership_state().mark_fn_return_owned(fn_name)
				tc.ownership_add_fn_return_slot(fn_name, slot_idx)
				return
			}
			if name == pname && tc.ownership_autofree_returns_param_variant_copy(fn_name, pi,
				expr_id, local_types[pname] or { Type(void_) }) {
				tc.ownership_state().mark_fn_return_owned(fn_name)
				tc.ownership_add_fn_return_slot(fn_name, slot_idx)
				return
			}
			if name == pname {
				tc.ownership_add_fn_return_param(fn_name, pi)
				tc.ownership_add_fn_return_param_slot(fn_name, pi, slot_idx)
				continue
			}
			if ownership_storage_key_is_descendant(name, pname) {
				// Autofree returns a clone of a slice of a by-value parameter, so the
				// caller owns the result rather than a view of the argument.
				if tc.autofree_mode && tc.ownership_expr_is_value_param_range(expr_id,
					local_types[pname] or { Type(void_) }) {
					tc.ownership_state().mark_fn_return_owned(fn_name)
					tc.ownership_add_fn_return_slot(fn_name, slot_idx)
					return
				}
				tc.ownership_add_fn_return_param_descendant(fn_name, pi, slot_idx, name[pname.len..],
					'', false, [fn_name])
			}
		}
		return
	}
	call_id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(call_id) {
		return
	}
	node := tc.a.nodes[int(call_id)]
	if node.kind == .prefix && node.op == .amp && node.children_count == 1 {
		mut child_id := tc.ownership_unwrap_expr(tc.a.child(&node, 0))
		if !tc.valid_node_id(child_id) {
			return
		}
		child := tc.a.node(child_id)
		if child.kind == .index && (child.value == 'range' || (child.children_count > 1
			&& tc.a.child_node(child, 1).kind == .range)) {
			child_id = tc.ownership_unwrap_expr(tc.a.child(child, 0))
		}
		child_name := tc.ownership_expr_ident_name(child_id)
		for pi, pname in param_names {
			if child_name != pname && !ownership_storage_key_is_descendant(child_name, pname) {
				continue
			}
			param_type := unalias_type(local_types[pname] or { Type(void_) })
			if child_name == pname && (param_type is Pointer
				|| tc.ownership_call_param_is_mut(fn_name, pi))
				&& unalias_type(unwrap_pointer(param_type)) is Array {
				tc.ownership_add_fn_return_param(fn_name, pi)
				tc.ownership_add_fn_return_param_slot(fn_name, pi, slot_idx)
			} else if child_name != pname && param_type is Pointer {
				tc.ownership_add_fn_return_param_descendant(fn_name, pi, slot_idx, child_name[pname.len..],
					'', false, [fn_name])
			}
		}
		return
	}
	if node.kind in [.if_expr, .match_stmt, .or_expr] {
		tc.ownership_prescan_conditional_return_param_sources(fn_name, call_id, slot_idx, param_names, local_types)
		return
	}
	if node.kind != .call {
		return
	}
	info := tc.ownership_prescan_call_info(node, local_types) or { return }
	param_slots := tc.ownership_state().ownership_fn_return_params[info.name] or {
		[]OwnershipReturnParamSlot{}
	}
	param_descs := tc.ownership_state().ownership_fn_return_param_descs[info.name] or {
		[]OwnershipReturnParamDescendant{}
	}
	for param_desc in param_descs {
		target_slot_idx := if tc.ownership_expr_is_multi_return(expr_id) {
			param_desc.slot_idx
		} else {
			slot_idx
		}
		tc.ownership_prescan_add_return_param_descendant_from_call_arg(fn_name, node, info, param_desc, target_slot_idx, param_names)
	}
	if param_slots.len > 0 {
		for param_slot in param_slots {
			target_slot_idx := if tc.ownership_expr_is_multi_return(expr_id) {
				param_slot.slot_idx
			} else {
				slot_idx
			}
			tc.ownership_prescan_add_return_param_from_call_arg(fn_name, node, info, param_slot.param_idx, target_slot_idx, param_names)
		}
		return
	}
	return_param_idxs := tc.ownership_state().ownership_fn_returns_param[info.name] or { []int{} }
	for callee_param_idx in return_param_idxs {
		tc.ownership_prescan_add_return_param_from_call_arg(fn_name, node, info, callee_param_idx, slot_idx, param_names)
	}
}

fn (mut tc TypeChecker) ownership_prescan_conditional_return_param_sources(fn_name string, id flat.NodeId, slot_idx int, param_names []string, local_types map[string]Type) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.if_expr {
			if node.children_count > 1 {
				then_tail := tc.branch_tail_expr_id(tc.a.child(&node, 1))
				tc.ownership_prescan_return_param_sources(fn_name, then_tail, slot_idx, param_names, local_types)
			}
			if node.children_count > 2 {
				else_id := tc.a.child(&node, 2)
				if tc.valid_node_id(else_id) && tc.a.nodes[int(else_id)].kind == .if_expr {
					tc.ownership_prescan_conditional_return_param_sources(fn_name, else_id, slot_idx, param_names, local_types)
				} else {
					else_tail := tc.branch_tail_expr_id(else_id)
					tc.ownership_prescan_return_param_sources(fn_name, else_tail, slot_idx, param_names, local_types)
				}
			}
		}
		.match_stmt {
			for i in 1 .. node.children_count {
				branch_id := tc.a.child(&node, i)
				if !tc.valid_node_id(branch_id) {
					continue
				}
				if tc.a.nodes[int(branch_id)].kind != .match_branch {
					continue
				}
				tail := tc.branch_tail_expr_id(branch_id)
				tc.ownership_prescan_return_param_sources(fn_name, tail, slot_idx, param_names, local_types)
			}
		}
		.or_expr {
			if node.children_count > 0 {
				tc.ownership_prescan_return_param_sources(fn_name, tc.a.child(&node, 0), slot_idx, param_names, local_types)
			}
			if node.children_count > 1 && node.value !in ['!', '?'] {
				fallback_tail := tc.branch_tail_expr_id(tc.a.child(&node, 1))
				tc.ownership_prescan_return_param_sources(fn_name, fallback_tail, slot_idx, param_names, local_types)
			}
		}
		else {}
	}
}

fn (mut tc TypeChecker) ownership_prescan_add_return_param_from_call_arg(fn_name string, node flat.Node, info CallInfo, callee_param_idx int, slot_idx int, param_names []string) {
	arg_id := tc.ownership_call_arg_for_return_param_info(node, info, callee_param_idx) or {
		return
	}
	if tc.ownership_call_returns_detached_array_header(info.name, callee_param_idx, arg_id) {
		return
	}
	arg_name := tc.ownership_expr_ident_name(arg_id)
	if arg_name.len == 0 {
		return
	}
	for pi, pname in param_names {
		if arg_name == pname {
			tc.ownership_add_fn_return_param(fn_name, pi)
			tc.ownership_add_fn_return_param_slot(fn_name, pi, slot_idx)
		}
	}
}

fn (mut tc TypeChecker) ownership_prescan_add_return_param_descendant_from_call_arg(fn_name string, node flat.Node, info CallInfo, callee_desc OwnershipReturnParamDescendant, slot_idx int, param_names []string) bool {
	source := tc.ownership_call_arg_for_return_param_source_info(node, info, callee_desc.param_idx, callee_desc.source_suffix) or { return false }
	arg_name := tc.ownership_expr_ident_name(source.arg_id)
	if arg_name.len == 0 {
		return false
	}
	for pi, pname in param_names {
		if arg_name == pname {
			// Passing the parameter itself does not grow the path, so it cannot diverge.
			tc.ownership_add_fn_return_param_descendant(fn_name, pi, slot_idx, source.source_suffix,
				callee_desc.target_suffix, callee_desc.source_is_prefix, ownership_return_param_via(callee_desc.via,
					fn_name))
			return true
		}
		if ownership_storage_key_is_descendant(arg_name, pname) {
			source_suffix, source_is_prefix, via := ownership_return_param_call_source(fn_name,
				arg_name[pname.len..], source.source_suffix, callee_desc.source_is_prefix,
				callee_desc.via)
			tc.ownership_add_fn_return_param_descendant(fn_name, pi, slot_idx, source_suffix, callee_desc.target_suffix,
				source_is_prefix, via)
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) ownership_prescan_return_call_name(expr_id flat.NodeId, local_types map[string]Type) string {
	call_id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(call_id) {
		return ''
	}
	node := tc.a.nodes[int(call_id)]
	if node.kind != .call {
		return ''
	}
	info := tc.ownership_prescan_call_info(node, local_types) or { return '' }
	return info.name
}

fn (mut tc TypeChecker) ownership_return_slot_indices(expr_id flat.NodeId, fallback_slot_idx int, call_name string) []int {
	if call_name != '' && tc.ownership_expr_is_multi_return(expr_id) {
		slots := tc.ownership_state().ownership_fn_return_slots[call_name] or { []int{} }
		if slots.len > 0 {
			return slots.clone()
		}
	}
	return [fallback_slot_idx]
}

fn (tc &TypeChecker) ownership_expr_is_multi_return(expr_id flat.NodeId) bool {
	expr_type := tc.resolve_type(expr_id)
	return expr_type is MultiReturn
}

fn (mut tc TypeChecker) ownership_add_fn_return_param(fn_name string, param_idx int) {
	if tc.ownership_builtin_returns_fresh_string(fn_name) { return }
	mut st := tc.ownership_state()
	st.own_summaries()
	mut params := st.ownership_fn_returns_param[fn_name] or { []int{} }
	if param_idx !in params {
		params << param_idx
		st.ownership_fn_returns_param[fn_name] = params
		st.log_summary_list_key(ownership_summary_fn_returns_param, fn_name)
	}
}

fn (mut tc TypeChecker) ownership_add_fn_return_array_header(fn_name string, param_idx int) {
	mut st := tc.ownership_state()
	st.own_summaries()
	mut params := st.ownership_fn_array_headers[fn_name] or { []int{} }
	if param_idx !in params {
		params << param_idx
		st.ownership_fn_array_headers[fn_name] = params
		st.log_summary_list_key(ownership_summary_fn_array_headers, fn_name)
	}
}

// A returned mutable parameter header borrows a managed caller array. Range and
// fixed-array arguments instead produce synthetic slice headers whose return
// lowering acquires independent storage, so their source owner is not retained.
fn (mut tc TypeChecker) ownership_call_returns_detached_array_header(fn_name string, param_idx int, arg_id flat.NodeId) bool {
	if param_idx !in tc.ownership_state().ownership_fn_array_headers[fn_name] {
		return false
	}
	clean_id := tc.ownership_unwrap_expr(arg_id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.node(clean_id)
	if node.kind == .index && (node.value == 'range' || (node.children_count > 1
		&& tc.a.child_node(node, 1).kind == .range)) {
		return true
	}
	return unalias_type(unwrap_pointer(tc.resolve_type(clean_id))) is ArrayFixed
}

fn (mut tc TypeChecker) ownership_add_fn_return_param_slot(fn_name string, param_idx int, slot_idx int) {
	if tc.ownership_builtin_returns_fresh_string(fn_name) { return }
	mut st := tc.ownership_state()
	for slot in st.ownership_fn_return_params[fn_name] or { []OwnershipReturnParamSlot{} } {
		if slot.param_idx == param_idx && slot.slot_idx == slot_idx {
			return
		}
	}
	st.own_summary_maps(ownership_summary_fn_return_params)
	mut slots := st.ownership_fn_return_params[fn_name] or { []OwnershipReturnParamSlot{} }
	slots << OwnershipReturnParamSlot{
		param_idx: param_idx
		slot_idx:  slot_idx
	}
	st.ownership_fn_return_params[fn_name] = slots
	st.log_summary_list_key(ownership_summary_fn_return_params, fn_name)
}

fn (mut tc TypeChecker) ownership_add_fn_return_slot(fn_name string, slot_idx int) {
	mut st := tc.ownership_state()
	existing := st.ownership_fn_return_slots[fn_name] or { []int{} }
	if slot_idx in existing {
		return
	}
	st.own_summary_maps(ownership_summary_fn_return_slots)
	mut slots := st.ownership_fn_return_slots[fn_name] or { []int{} }
	slots << slot_idx
	st.ownership_fn_return_slots[fn_name] = slots
	st.log_summary_list_key(ownership_summary_fn_return_slots, fn_name)
}

fn (mut tc TypeChecker) ownership_add_fn_return_descendant(fn_name string, slot_idx int, suffix string, type_name_id u32) {
	if fn_name == '' || slot_idx < 0 || suffix == '' {
		return
	}
	mut st := tc.ownership_state()
	for desc in st.ownership_fn_return_descs[fn_name] or { []OwnershipReturnDescendant{} } {
		if desc.slot_idx == slot_idx && desc.suffix == suffix {
			return
		}
	}
	st.own_summary_maps(ownership_summary_fn_return_descs)
	mut descs := st.ownership_fn_return_descs[fn_name] or { []OwnershipReturnDescendant{} }
	descs << OwnershipReturnDescendant{
		slot_idx:  slot_idx
		suffix:    suffix
		type_name: if type_name_id != 0 { type_name_id } else { flat.source_type_string }
	}
	st.ownership_fn_return_descs[fn_name] = descs
	st.log_summary_list_key(ownership_summary_fn_return_descs, fn_name)
}

fn (mut tc TypeChecker) ownership_add_fn_return_param_descendant(fn_name string, param_idx int, slot_idx int, source_suffix string, target_suffix string, source_is_prefix bool, via []string) {
	if fn_name == '' || param_idx < 0 || slot_idx < 0 || tc.ownership_builtin_returns_fresh_string(fn_name)
		|| (source_suffix == '' && target_suffix == '' && !source_is_prefix) {
		return
	}
	if return_type := tc.fn_ret_types[fn_name] {
		is_multi_return := multi_return_payload_type(return_type) != none
		if slot_idx == 0 || is_multi_return {
			projection := if is_multi_return {
				'[${slot_idx}]${target_suffix}'
			} else {
				target_suffix
			}
			if projected_type := tc.returned_receiver_projection_type(return_type, projection) {
				// A scalar field copies its value, not its parameter's storage. Preserve
				// unknown projections conservatively until their concrete type is known.
				if returned_value_is_scalar_copy(projected_type) {
					return
				}
			}
		}
	}
	mut st := tc.ownership_state()
	candidate := OwnershipReturnParamDescendant{
		param_idx:        param_idx
		slot_idx:         slot_idx
		source_suffix:    source_suffix
		target_suffix:    target_suffix
		source_is_prefix: source_is_prefix
		via:              via
	}
	for desc in st.ownership_fn_return_param_descs[fn_name] or {
		[]OwnershipReturnParamDescendant{}
	} {
		if ownership_return_param_desc_subsumes(desc, candidate) {
			return
		}
	}
	st.own_summary_maps(ownership_summary_fn_return_param_descs)
	mut descs := st.ownership_fn_return_param_descs[fn_name] or {
		[]OwnershipReturnParamDescendant{}
	}
	descs << candidate
	st.ownership_fn_return_param_descs[fn_name] = descs
	st.log_summary_list_key(ownership_summary_fn_return_param_descs, fn_name)
}

fn (mut tc TypeChecker) ownership_add_fn_param_descendant(fn_name string, param_idx int, suffix string, type_name_id u32) {
	if fn_name == '' || param_idx < 0 || suffix == '' {
		return
	}
	mut st := tc.ownership_state()
	for desc in st.ownership_fn_param_descs[fn_name] or { []OwnershipParamDescendant{} } {
		if desc.param_idx == param_idx && desc.suffix == suffix {
			return
		}
	}
	st.own_summary_maps(ownership_summary_fn_param_descs)
	mut descs := st.ownership_fn_param_descs[fn_name] or { []OwnershipParamDescendant{} }
	descs << OwnershipParamDescendant{
		param_idx: param_idx
		suffix:    suffix
		type_name: if type_name_id != 0 { type_name_id } else { flat.source_type_string }
	}
	st.ownership_fn_param_descs[fn_name] = descs
	st.log_summary_list_key(ownership_summary_fn_param_descs, fn_name)
	st.ownership_fn_param_desc_count++
	tc.ownership_note_fn_param_change(fn_name)
}

fn (mut tc TypeChecker) ownership_prescan_owned_call_params(items []OwnershipFnScanItem, max_rounds int) {
	if tc.autofree_mode || items.len == 0 {
		return
	}
	tc.ownership_param_item_by_name = map[string]int{}
	for item_idx, item in items {
		tc.ownership_param_item_by_name[item.name] = item_idx
	}
	// Return inference has already walked every non-void body with the same
	// owned-call scanner, except for deferred bodies. Seed this fixed point with
	// void bodies, bodies containing defers, and non-void bodies whose parameter
	// ownership changed; rescanning every other non-void body duplicated most of
	// the ownership prescan.
	mut pending := []bool{len: items.len}
	mut initial_items := 0
	for item_idx, item in items {
		node := tc.a.nodes[item.idx]
		if node.typ == 0 || node.typ == flat.source_type_void || tc.ownership_node_contains_defer(node)
			|| tc.ownership_fn_has_owned_param_state(item.name, node) {
			pending[item_idx] = true
			initial_items++
		}
	}
	tc.timing_profile('  [ttime]   ownership params initial ${initial_items}/${items.len} functions')
	mut rounds := 0
	mut not_converged_idx := -1
	for {
		rounds++
		mut r := tc
		// See ownership_prescan_fn_returns: a round arena needs private fork interners.
		round_scope := check_worker_scope_begin(tc.scope_parallel_check_workers)
		if round_scope != unsafe { nil } {
			r = tc.ownership_prescan_round_fork()
		}
		r.ownership_param_changed_items = []bool{len: items.len}
		r.ownership_param_track_changes = true
		mut scanned_items := 0
		for item_idx, item in items {
			if !pending[item_idx] {
				continue
			}
			if rounds > max_rounds {
				not_converged_idx = item_idx
				break
			}
			scanned_items++
			r.ownership_param_current_item = item_idx
			r.cur_file = item.file
			r.cur_module = item.module
			if !isnil(r.body_resolve_memo) {
				r.body_resolve_memo.begin(item.range_lo, item.idx)
			}
			r.ownership_prescan_fn_owned_call_params(item.name, r.a.nodes[item.idx])
		}
		r.ownership_param_track_changes = false
		check_worker_scope_leave(round_scope)
		mut done := not_converged_idx >= 0
		mut next_pending := pending
		if !done {
			mut changed_items := 0
			for changed in r.ownership_param_changed_items {
				if changed {
					changed_items++
				}
			}
			r.timing_profile('  [ttime]   ownership params round ${rounds}: ${scanned_items} scanned, ${changed_items} changed')
			if changed_items == 0 {
				done = true
			} else {
				next_pending = r.ownership_param_changed_items.clone()
			}
		}
		if round_scope != unsafe { nil } {
			tc.ownership_prescan_round_promote(r)
			tc.ownership_merge_parallel_check_worker(r)
			check_worker_scope_free(round_scope)
		}
		if done {
			break
		}
		pending = next_pending.clone()
	}
	tc.ownership_param_track_changes = false
	tc.ownership_param_current_item = -1
	tc.ownership_param_item_by_name = map[string]int{}
	tc.ownership_param_changed_items = []bool{}
	tc.timing_profile('  [ttime]   ownership params prescan ${rounds} rounds')
	if not_converged_idx >= 0 {
		tc.ownership_report_prescan_no_convergence(items[not_converged_idx], rounds,
			'ownership parameter inference')
	}
}

fn (tc &TypeChecker) ownership_node_contains_defer(node flat.Node) bool {
	for i in 0 .. node.children_count {
		child := tc.a.child_node(&node, i)
		if child.kind == .defer_stmt || tc.ownership_node_contains_defer(child) {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) ownership_fn_has_owned_param_state(fn_name string, node flat.Node) bool {
	st := tc.ownership_state()
	if descs := st.ownership_fn_param_descs[fn_name] {
		if descs.len > 0 {
			return true
		}
	}
	mut param_idx := 0
	for i in 0 .. node.children_count {
		if tc.a.child_node(&node, i).kind != .param {
			continue
		}
		if '${fn_name}__param_${param_idx}' in st.ownership_fn_params {
			return true
		}
		param_idx++
	}
	return false
}

fn (mut tc TypeChecker) ownership_note_fn_param_change(fn_name string) {
	if !tc.ownership_param_track_changes || fn_name == '' {
		return
	}
	item_idx := tc.ownership_param_item_by_name[fn_name] or { return }
	if item_idx >= 0 && item_idx < tc.ownership_param_changed_items.len {
		tc.ownership_param_changed_items[item_idx] = true
	}
}

fn (mut tc TypeChecker) ownership_mark_fn_param_owned(fn_name string, param_idx int) {
	if fn_name == '' || param_idx < 0 {
		return
	}
	mut st := tc.ownership_state()
	key := '${fn_name}__param_${param_idx}'
	if key in st.ownership_fn_params {
		return
	}
	st.mark_fn_param_key_owned(key)
	tc.ownership_note_fn_param_change(fn_name)
}

fn (mut tc TypeChecker) ownership_prescan_fn_owned_call_params(fn_name string, fn_node flat.Node) {
	mut st := tc.ownership_state()
	saved_cur_fn := st.cur_fn
	saved_fn_value_vars := st.ownership_fn_value_vars.clone()
	st.cur_fn = fn_name
	st.ownership_fn_value_vars = map[string]string{}
	mut owned_locals := map[string]bool{}
	mut local_types := map[string]Type{}
	for i in 0 .. fn_node.children_count {
		child := tc.a.child_node(&fn_node, i)
		if child.kind != .param || child.value.len == 0 {
			continue
		}
		child_type := tc.parse_type(child.typ)
		local_types[child.value] = child_type
		key := '${fn_name}__param_${i}'
		if key in st.ownership_fn_params || tc.ownership_type_is_owned(child_type) {
			owned_locals[child.value] = true
		}
	}
	param_descs := st.ownership_fn_param_descs[fn_name] or { []OwnershipParamDescendant{} }
	for desc in param_descs {
		if desc.param_idx < 0 || desc.param_idx >= fn_node.children_count {
			continue
		}
		child := tc.a.child_node(&fn_node, desc.param_idx)
		if child.kind != .param || child.value.len == 0 {
			continue
		}
		key := child.value + desc.suffix
		owned_locals[key] = true
		local_types[key] = tc.parse_type(desc.type_name)
	}
	for i in 0 .. fn_node.children_count {
		child_id := tc.a.child(&fn_node, i)
		child := tc.a.nodes[int(child_id)]
		if child.kind == .param {
			continue
		}
		tc.ownership_prescan_node_for_owned_calls(child_id, mut owned_locals, mut local_types)
	}
	st.cur_fn = saved_cur_fn
	st.ownership_fn_value_vars = saved_fn_value_vars.clone()
}

fn (mut tc TypeChecker) ownership_prescan_fn_literal_owned_call_params(id flat.NodeId, node flat.Node) bool {
	mut st := tc.ownership_state()
	before := st.ownership_fn_params.len
	before_descs := tc.ownership_fn_param_desc_count()
	fn_name := ownership_fn_literal_name(st.cur_fn, id)
	if tc.ownership_param_track_changes && tc.ownership_param_current_item >= 0 {
		tc.ownership_param_item_by_name[fn_name] = tc.ownership_param_current_item
	}
	tc.ownership_register_fn_literal_signature(fn_name, node)
	saved_cur_fn := st.cur_fn
	saved_fn_value_vars := st.ownership_fn_value_vars.clone()
	st.cur_fn = fn_name
	st.ownership_fn_value_vars = map[string]string{}
	mut owned_locals := map[string]bool{}
	mut local_types := map[string]Type{}
	mut param_idx := 0
	for i in 0 .. node.children_count {
		child := tc.a.child_node(&node, i)
		if child.kind != .param || child.value.len == 0 {
			continue
		}
		child_type := tc.parse_type(child.typ)
		local_types[child.value] = child_type
		key := '${fn_name}__param_${param_idx}'
		if key in st.ownership_fn_params || tc.ownership_type_is_owned(child_type) {
			owned_locals[child.value] = true
		}
		param_idx++
	}
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		child := tc.a.nodes[int(child_id)]
		if child.kind == .param || child.kind == .ident {
			continue
		}
		tc.ownership_prescan_node_for_owned_calls(child_id, mut owned_locals, mut local_types)
	}
	changed := st.ownership_fn_params.len != before
		|| tc.ownership_fn_param_desc_count() != before_descs
	st.cur_fn = saved_cur_fn
	st.ownership_fn_value_vars = saved_fn_value_vars.clone()
	return changed
}

fn (mut tc TypeChecker) ownership_fn_param_desc_count() int {
	st := tc.ownership_state()
	return st.ownership_fn_param_desc_count
}

fn (mut tc TypeChecker) ownership_prescan_node_for_owned_calls(id flat.NodeId, mut owned_locals map[string]bool, mut local_types map[string]Type) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.decl_assign, .assign, .selector_assign, .index_assign {
			tc.ownership_prescan_assign_for_owned_calls(node, mut owned_locals, mut local_types)
		}
		.fn_decl {
			return
		}
		else {
			_ := tc.ownership_prescan_expr_for_owned_calls(id, mut owned_locals, mut local_types)
		}
	}
}

fn (mut tc TypeChecker) ownership_prescan_assign_for_owned_calls(node flat.Node, mut owned_locals map[string]bool, mut local_types map[string]Type) {
	if tc.ownership_prescan_multi_return_assign_for_owned_calls(node, mut owned_locals, mut local_types) {
		return
	}
	mut i := 0
	for i + 1 < node.children_count {
		lhs_id := tc.a.child(&node, i)
		rhs_id := tc.a.child(&node, i + 1)
		lhs_name := tc.ownership_lhs_name(lhs_id)
		if lhs_name.len > 0 && lhs_name != '_'
			&& tc.ownership_prescan_assign_literal_to_name(lhs_name, rhs_id, mut owned_locals, mut local_types) {
			tc.ownership_track_fn_value_binding(lhs_name, rhs_id)
			i += 2
			continue
		}
		rhs_owned := tc.ownership_prescan_expr_for_owned_calls(rhs_id, mut owned_locals, mut local_types)
		rhs_name := tc.ownership_expr_ident_name(rhs_id)
		if rhs_owned && rhs_name.len > 0 {
			owned_locals.delete(rhs_name)
		}
		if lhs_name.len > 0 && lhs_name != '_' {
			local_types[lhs_name] = tc.ownership_prescan_assigned_type(rhs_id, local_types)
			tc.ownership_track_fn_value_binding(lhs_name, rhs_id)
			if rhs_name.len > 0 {
				tc.ownership_prescan_transfer_owned_descendants(rhs_name, lhs_name, mut owned_locals, mut local_types)
			}
			if rhs_owned {
				owned_locals[lhs_name] = true
			} else {
				owned_locals.delete(lhs_name)
			}
		}
		i += 2
	}
}

// Bodies are not checked yet, so a call on a local receiver, such as `i.str()`, can still
// resolve to Unknown. Autofree takes a string result from the callee's declaration, which
// lets the return prescan recognize builtin string methods on the new local.
fn (mut tc TypeChecker) ownership_prescan_assigned_type(rhs_id flat.NodeId, local_types map[string]Type) Type {
	typ := tc.resolve_type(rhs_id)
	if !tc.autofree_mode || typ !is Unknown {
		return typ
	}
	node := tc.a.node(tc.ownership_unwrap_expr(rhs_id))
	if node.kind != .call {
		return typ
	}
	info := tc.ownership_prescan_call_info(*node, local_types) or { return typ }
	// A struct is typed too, such as `name := t.coll.name()` on an alias field, so
	// that a returned field of it (`return name.schema`) is known to be a string.
	if info.return_type is String || unalias_type(info.return_type) is Struct {
		return info.return_type
	}
	return typ
}

fn (mut tc TypeChecker) ownership_prescan_multi_return_assign_for_owned_calls(node flat.Node, mut owned_locals map[string]bool, mut local_types map[string]Type) bool {
	if node.children_count < 3 {
		return false
	}
	rhs_id := tc.a.child(&node, 1)
	rhs_type := tc.resolve_type(rhs_id)
	if rhs_type !is MultiReturn {
		return false
	}
	_ := tc.ownership_prescan_expr_for_owned_calls(rhs_id, mut owned_locals, mut local_types)
	mut lhs_ids := []flat.NodeId{}
	lhs_ids << tc.a.child(&node, 0)
	for i in 2 .. node.children_count {
		lhs_ids << tc.a.child(&node, i)
	}
	call_id := if tc.autofree_mode && node.kind == .decl_assign {
		tc.ownership_multi_return_call_id(rhs_id)
	} else {
		rhs_id
	}
	call_name := tc.ownership_prescan_return_call_name(call_id, local_types)
	owned_slots := tc.ownership_state().ownership_fn_return_slots[call_name] or { []int{} }
	return_descs := tc.ownership_state().ownership_fn_return_descs[call_name] or {
		[]OwnershipReturnDescendant{}
	}
	for i, lhs_id in lhs_ids {
		if i >= rhs_type.types.len {
			continue
		}
		lhs_name := tc.ownership_lhs_name(lhs_id)
		if lhs_name.len == 0 || lhs_name == '_' {
			continue
		}
		local_types[lhs_name] = rhs_type.types[i]
		mut marked := false
		if i in owned_slots || tc.ownership_type_is_owned(rhs_type.types[i]) {
			owned_locals[lhs_name] = true
			marked = true
		}
		for desc in return_descs {
			if desc.slot_idx != i {
				continue
			}
			target_name := lhs_name + desc.suffix
			owned_locals[target_name] = true
			local_types[target_name] = tc.parse_type(desc.type_name)
			marked = true
		}
		if !marked {
			owned_locals.delete(lhs_name)
		}
	}
	return true
}

fn (mut tc TypeChecker) ownership_prescan_mark_storage_from_expr(target_name string, expr_id flat.NodeId, mut owned_locals map[string]bool, mut local_types map[string]Type) bool {
	if target_name == '' {
		return false
	}
	id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(id) {
		return false
	}
	if tc.ownership_prescan_assign_literal_to_name(target_name, id, mut owned_locals, mut local_types) {
		return true
	}
	expr_owned := tc.ownership_prescan_expr_for_owned_calls(id, mut owned_locals, mut local_types)
	source_name := tc.ownership_expr_ident_name(id)
	mut marked := false
	if source_name.len > 0
		&& tc.ownership_prescan_transfer_owned_descendants(source_name, target_name, mut owned_locals, mut local_types) {
		marked = true
	}
	local_types[target_name] = tc.resolve_type(id)
	if expr_owned {
		tc.ownership_prescan_consume_local(id, mut owned_locals)
		owned_locals[target_name] = true
		return true
	}
	if !marked && !tc.ownership_prescan_has_owned_descendant(target_name, owned_locals) {
		owned_locals.delete(target_name)
	}
	return marked
}

fn (mut tc TypeChecker) ownership_prescan_assign_literal_to_name(lhs_name string, rhs_id flat.NodeId, mut owned_locals map[string]bool, mut local_types map[string]Type) bool {
	id := tc.ownership_unwrap_expr(rhs_id)
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .struct_init {
		init_type := tc.parse_type(node.source_value_id())
		fields := if init_type is Struct {
			tc.structs[init_type.source_type_id()] or { []StructField{} }
		} else {
			[]StructField{}
		}
		mut explicit_fields := map[string]bool{}
		for i in 0 .. node.children_count {
			field := tc.a.child_node(&node, i)
			if field.kind != .field_init || field.children_count == 0 {
				continue
			}
			mut field_name := field.value
			if field_name.len == 0 && i < fields.len {
				field_name = fields[i].name
			}
			if field_name.len == 0 {
				continue
			}
			explicit_fields[field_name] = true
			value_id := tc.a.child(field, 0)
			target_name := '${lhs_name}.${field_name}'
			tc.ownership_prescan_mark_storage_from_expr(target_name, value_id, mut owned_locals, mut local_types)
		}
		if init_type is Struct {
			if decl := tc.ownership_struct_decl_node(init_type.source_type_id()) {
				for i in 0 .. decl.children_count {
					field := tc.a.child_node(decl, i)
					if field.kind != .field_decl || field.children_count == 0
						|| field.value.len == 0 || field.value in explicit_fields {
						continue
					}
					target_name := '${lhs_name}.${field.value}'
					default_id := tc.a.child(field, 0)
					tc.ownership_prescan_mark_storage_from_expr(target_name, default_id, mut owned_locals, mut local_types)
				}
			}
		}
		resolved := tc.resolve_type(id)
		local_types[lhs_name] = resolved
		if tc.ownership_type_is_owned(resolved) {
			owned_locals[lhs_name] = true
		} else {
			owned_locals.delete(lhs_name)
		}
		return true
	}
	if node.kind == .array_literal {
		for i in 0 .. node.children_count {
			elem_id := tc.a.child(&node, i)
			target_name := '${lhs_name}[${i}]'
			tc.ownership_prescan_mark_storage_from_expr(target_name, elem_id, mut owned_locals, mut local_types)
		}
		// Keep the postfix `!` type of inferred fixed-array literals. Their
		// elements use the unwrapped literal, but a later slice copies fixed storage.
		local_types[lhs_name] = tc.resolve_type(rhs_id)
		tc.ownership_prescan_note_literal_owner(lhs_name, id, mut owned_locals)
		return true
	}
	if node.kind == .array_init {
		mut elem_idx := 0
		for i in 0 .. node.children_count {
			child_id := tc.a.child(&node, i)
			child := tc.a.nodes[int(child_id)]
			if child.kind == .field_init {
				if child.value == 'init' && child.children_count > 0 {
					init_id := tc.a.child(&child, 0)
					target_name := '${lhs_name}[*]'
					tc.ownership_prescan_mark_storage_from_expr(target_name, init_id, mut owned_locals, mut local_types)
				}
				continue
			}
			target_name := '${lhs_name}[${elem_idx}]'
			tc.ownership_prescan_mark_storage_from_expr(target_name, child_id, mut owned_locals, mut local_types)
			elem_idx++
		}
		local_types[lhs_name] = tc.resolve_type(id)
		tc.ownership_prescan_note_literal_owner(lhs_name, id, mut owned_locals)
		return true
	}
	if node.kind == .map_init {
		for i := 0; i < node.children_count; i += 2 {
			key_id := tc.a.child(&node, i)
			key_target := ownership_map_key_storage_name(lhs_name)
			// Map storage clones its keys, so a named key stays owned by its source.
			if tc.ownership_expr_ident_name(key_id).len > 0 {
				_ = tc.ownership_prescan_expr_for_owned_calls(key_id, mut owned_locals, mut local_types)
			} else {
				tc.ownership_prescan_mark_storage_from_expr(key_target, key_id, mut owned_locals, mut local_types)
			}
			if i + 1 >= node.children_count {
				break
			}
			value_id := tc.a.child(&node, i + 1)
			key_part := tc.ownership_index_key_part(key_id)
			if key_part.len == 0 {
				value_owned := tc.ownership_prescan_expr_for_owned_calls(value_id, mut owned_locals, mut local_types)
				if value_owned {
					tc.ownership_prescan_consume_local(value_id, mut owned_locals)
				}
				continue
			}
			target_name := '${lhs_name}[${key_part}]'
			tc.ownership_prescan_mark_storage_from_expr(target_name, value_id, mut owned_locals, mut local_types)
		}
		local_types[lhs_name] = tc.resolve_type(id)
		// Branch merging keeps owners from any path. For a map return, only
		// the whole-function freshness check can rule out a borrowed reassignment.
		if tc.ownership_state().prescan_map_returns == .not_tracked {
			tc.ownership_prescan_note_literal_owner(lhs_name, id, mut owned_locals)
		} else {
			owned_locals.delete(lhs_name)
		}
		return true
	}
	if node.kind == .assoc {
		if node.children_count == 0 {
			return false
		}
		init_type := tc.resolve_type(id)
		if init_type !is Struct {
			return false
		}
		fields := tc.structs[(init_type as Struct).source_type_id()] or { []StructField{} }
		mut explicit_fields := map[string]bool{}
		for i in 1 .. node.children_count {
			field := tc.a.child_node(&node, i)
			if field.kind != .field_init || field.children_count == 0 {
				continue
			}
			mut field_name := field.value
			field_idx := i - 1
			if field_name.len == 0 && field_idx < fields.len {
				field_name = fields[field_idx].name
			}
			if field_name.len > 0 {
				explicit_fields[field_name] = true
			}
		}
		tc.ownership_prescan_transfer_assoc_base_to_name(lhs_name, tc.a.child(&node, 0), explicit_fields, mut owned_locals, mut local_types)
		for i in 1 .. node.children_count {
			field := tc.a.child_node(&node, i)
			if field.kind != .field_init || field.children_count == 0 {
				continue
			}
			mut field_name := field.value
			field_idx := i - 1
			if field_name.len == 0 && field_idx < fields.len {
				field_name = fields[field_idx].name
			}
			if field_name.len == 0 {
				continue
			}
			target_name := '${lhs_name}.${field_name}'
			tc.ownership_prescan_mark_storage_from_expr(target_name, tc.a.child(field, 0), mut owned_locals, mut local_types)
		}
		resolved := tc.resolve_type(id)
		local_types[lhs_name] = resolved
		if tc.ownership_type_is_owned(resolved) {
			owned_locals[lhs_name] = true
		} else {
			owned_locals.delete(lhs_name)
		}
		return true
	}
	return false
}

fn (mut tc TypeChecker) ownership_prescan_transfer_assoc_base_to_name(lhs_name string, base_id flat.NodeId, explicit_fields map[string]bool, mut owned_locals map[string]bool, mut local_types map[string]Type) bool {
	base_name := tc.ownership_expr_ident_name(base_id)
	if base_name.len == 0 {
		return tc.ownership_prescan_mark_storage_from_expr(lhs_name, base_id, mut owned_locals, mut local_types)
	}
	mut marked := false
	if base_name in owned_locals {
		source_type := local_types[base_name] or { tc.resolve_type(base_id) }
		owned_locals.delete(base_name)
		owned_locals[lhs_name] = true
		local_types[lhs_name] = source_type
		marked = true
	}
	for source_name in ownership_prescan_owned_descendant_names(base_name, owned_locals) {
		if ownership_assoc_base_descendant_overridden(base_name, source_name, explicit_fields) {
			continue
		}
		suffix := source_name[base_name.len..]
		target_name := lhs_name + suffix
		source_type := local_types[source_name] or { Type(String{}) }
		owned_locals.delete(source_name)
		owned_locals[target_name] = true
		local_types[target_name] = source_type
		marked = true
	}
	return marked
}

// Under -autofree an array or map literal is new storage that its owner frees.
// So a function that returns one (or a local that holds one) returns an owned
// value, and its callers free it. A fixed array has no storage to free.
// A caller frees an owned array's elements with it, so an array whose elements
// need destruction is owned only through the freshness proof that records
// `fresh_array_returns`. Owning it here would make the caller's cleanup depend on
// whether the callee's body was checked first (its return descendants win then),
// and would free shared elements such as an appended local more than once.
fn (tc &TypeChecker) ownership_prescan_literal_is_owned(id flat.NodeId) bool {
	if !tc.autofree_mode {
		return false
	}
	typ := unalias_type(tc.resolve_type(id))
	if typ is ArrayFixed {
		return false
	}
	if typ is Array && tc.ownership_type_requires_destruction(typ.elem_type) {
		return false
	}
	return true
}

// ownership_prescan_note_literal_owner records whether the local `lhs_name`
// owns the literal `id` that is assigned to it (see
// ownership_prescan_literal_is_owned).
fn (tc &TypeChecker) ownership_prescan_note_literal_owner(lhs_name string, id flat.NodeId, mut owned_locals map[string]bool) {
	if tc.ownership_prescan_literal_is_owned(id) {
		owned_locals[lhs_name] = true
	} else {
		owned_locals.delete(lhs_name)
	}
}

fn (mut tc TypeChecker) ownership_prescan_expr_for_owned_calls(id flat.NodeId, mut owned_locals map[string]bool, mut local_types map[string]Type) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .ident {
		return node.value in owned_locals
	}
	if node.children_count == 0 && node.kind !in [.struct_init, .fn_literal, .call] {
		return false
	}
	// Prescanning runs before lexical scopes are seeded. Recognize constructors
	// from their declared names, then follow payloads with the local type map.
	if payload_id := tc.ownership_sum_constructor_payload(id) {
		if tc.ownership_sum_payload_is_fresh_literal(payload_id) { return true }
		return tc.ownership_prescan_expr_for_owned_calls(payload_id, mut owned_locals, mut local_types)
	}
	if owned_locals.len > 0 {
		name := tc.ownership_expr_ident_name(id)
		if name in owned_locals {
			return true
		}
	}
	match node.kind {
		.paren, .expr_stmt, .cast_expr {
			if node.children_count > 0 {
				return tc.ownership_prescan_expr_for_owned_calls(tc.a.child(&node, 0), mut owned_locals, mut local_types)
			}
			return false
		}
		.call {
			return tc.ownership_prescan_call_for_owned_calls(id, node, false, mut owned_locals, mut local_types)
		}
		.index {
			for i in 0 .. node.children_count {
				tc.ownership_prescan_node_for_owned_calls(tc.a.child(&node, i), mut owned_locals, mut local_types)
			}
			if node.value != 'range' || node.children_count == 0
				|| tc.ownership_string_range_is_borrowed(id) {
				return false
			}
			mut base_id := tc.ownership_unwrap_expr(tc.a.child(&node, 0))
			base := tc.a.node(base_id)
			if base.kind == .prefix && base.op == .mul && base.children_count > 0 {
				base_id = tc.ownership_unwrap_expr(tc.a.child(base, 0))
			}
			base_name := tc.ownership_expr_ident_name(base_id)
			mut base_type := local_types[base_name] or { tc.resolve_type(base_id) }
			if !tc.ownership_type_is_string(base_type) {
				for name, typ in local_types {
					if ownership_storage_key_is_descendant(base_name, name) {
						if projected := tc.returned_receiver_projection_type(unwrap_all_pointers(typ), base_name[name.len..]) {
							base_type = projected
							break
						}
					}
				}
			}
			return tc.ownership_type_is_string(base_type)
				|| (tc.autofree_mode && unalias_type(unwrap_all_pointers(base_type)) is ArrayFixed)
		}
		.if_expr {
			owned := tc.ownership_prescan_if_expr_for_owned_calls(node, mut owned_locals, mut local_types)
			return owned || tc.ownership_prescan_conditional_is_fresh_string(id)
		}
		.match_stmt {
			owned := tc.ownership_prescan_match_expr_for_owned_calls(node, mut owned_locals, mut local_types)
			return owned || tc.ownership_prescan_conditional_is_fresh_string(id)
		}
		.or_expr {
			return tc.ownership_prescan_or_expr_for_owned_calls(node, mut owned_locals, mut local_types)
		}
		.fn_literal {
			_ := tc.ownership_prescan_fn_literal_owned_call_params(id, node)
			return false
		}
		.struct_init {
			for i in 0 .. node.children_count {
				field := tc.a.child_node(&node, i)
				if field.children_count > 0 {
					value_id := tc.a.child(field, 0)
					value_owned := tc.ownership_prescan_expr_for_owned_calls(value_id, mut owned_locals, mut local_types)
					if value_owned {
						tc.ownership_prescan_consume_local(value_id, mut owned_locals)
					}
				}
			}
			return tc.ownership_type_is_owned(tc.resolve_type(id))
		}
		.array_literal, .array_init, .map_init {
			for i in 0 .. node.children_count {
				elem_id := tc.a.child(&node, i)
				elem_owned := tc.ownership_prescan_expr_for_owned_calls(elem_id, mut owned_locals, mut local_types)
				if elem_owned {
					tc.ownership_prescan_consume_local(elem_id, mut owned_locals)
				}
			}
			return tc.ownership_prescan_literal_is_owned(id)
		}
		else {}
	}

	for i in 0 .. node.children_count {
		tc.ownership_prescan_node_for_owned_calls(tc.a.child(&node, i), mut owned_locals, mut local_types)
	}
	return false
}

// ownership_prescan_conditional_is_fresh_string reports an `if` or `match` of new strings that
// owns its value. A returned one doesn't prove that the function returns new strings, because
// another `return` can give back a borrowed string. fresh_string_returns decides that.
fn (mut tc TypeChecker) ownership_prescan_conditional_is_fresh_string(id flat.NodeId) bool {
	if !tc.autofree_mode || !tc.ownership_fresh_string_conditional(id) { return false }
	st := tc.ownership_state()
	return !st.prescan_return_expr || !tc.ownership_type_returns_string(tc.fn_ret_types[st.cur_fn] or {
		Type(void_)
	})
}

fn (mut tc TypeChecker) ownership_prescan_if_expr_for_owned_calls(node flat.Node, mut owned_locals map[string]bool, mut local_types map[string]Type) bool {
	if node.children_count == 0 {
		return false
	}
	_ := tc.ownership_prescan_expr_for_owned_calls(tc.a.child(&node, 0), mut owned_locals, mut local_types)
	mut branch_owned := []map[string]bool{}
	mut branch_types := []map[string]Type{}
	mut result_owned := false
	if node.children_count > 1 {
		then_id := tc.a.child(&node, 1)
		mut then_owned, mut then_types := ownership_clone_prescan_branch(owned_locals, local_types)
		if tc.ownership_prescan_branch_tail_for_owned_calls(then_id, mut then_owned, mut then_types) {
			result_owned = true
		}
		if !tc.stmt_definitely_returns(then_id) {
			branch_owned << then_owned
			branch_types << then_types
		}
	}
	if node.children_count > 2 {
		else_id := tc.a.child(&node, 2)
		mut else_owned, mut else_types := ownership_clone_prescan_branch(owned_locals, local_types)
		if tc.ownership_prescan_branch_tail_for_owned_calls(else_id, mut else_owned, mut else_types) {
			result_owned = true
		}
		if !tc.stmt_definitely_returns(else_id) {
			branch_owned << else_owned
			branch_types << else_types
		}
	} else {
		branch_owned << owned_locals
		branch_types << local_types
	}
	tc.ownership_prescan_merge_branch_states(branch_owned, branch_types, mut owned_locals, mut local_types)
	return result_owned
}

fn (mut tc TypeChecker) ownership_prescan_match_expr_for_owned_calls(node flat.Node, mut owned_locals map[string]bool, mut local_types map[string]Type) bool {
	if node.children_count == 0 {
		return false
	}
	_ := tc.ownership_prescan_expr_for_owned_calls(tc.a.child(&node, 0), mut owned_locals, mut local_types)
	mut branch_owned := []map[string]bool{}
	mut branch_types := []map[string]Type{}
	mut result_owned := false
	mut has_else := false
	for i in 1 .. node.children_count {
		branch_id := tc.a.child(&node, i)
		if !tc.valid_node_id(branch_id) {
			continue
		}
		branch := tc.a.nodes[int(branch_id)]
		if branch.kind != .match_branch {
			continue
		}
		if branch.value == 'else' {
			has_else = true
		}
		mut cur_owned, mut cur_types := ownership_clone_prescan_branch(owned_locals, local_types)
		if tc.ownership_prescan_branch_tail_for_owned_calls(branch_id, mut cur_owned, mut cur_types) {
			result_owned = true
		}
		if !tc.match_branch_definitely_returns(branch) {
			branch_owned << cur_owned
			branch_types << cur_types
		}
	}
	if !has_else && !tc.match_covers_all_variants(node) {
		branch_owned << owned_locals
		branch_types << local_types
	}
	tc.ownership_prescan_merge_branch_states(branch_owned, branch_types, mut owned_locals, mut local_types)
	return result_owned
}

fn (mut tc TypeChecker) ownership_prescan_or_expr_for_owned_calls(node flat.Node, mut owned_locals map[string]bool, mut local_types map[string]Type) bool {
	if node.children_count == 0 {
		return false
	}
	success_id := tc.ownership_unwrap_expr(tc.a.child(&node, 0))
	if !tc.valid_node_id(success_id) { return false }
	success := tc.a.nodes[int(success_id)]
	success_type := if success.kind == .call {
		if info := tc.ownership_prescan_call_info(success, local_types) {
			info.return_type
		} else {
			Type(Unknown{})
		}
	} else {
		local_types[tc.ownership_expr_ident_name(success_id)] or { Type(Unknown{}) }
	}
	sum_success := tc.sum_escape_has_pointer_variant(sum_escape_success_type(success_type))
	success_owned := if success.kind == .call {
		tc.ownership_prescan_call_for_owned_calls(success_id, success, sum_success, mut owned_locals, mut local_types)
	} else {
		tc.ownership_prescan_expr_for_owned_calls(success_id, mut owned_locals, mut local_types)
	}
	if node.children_count < 2 || node.value in ['!', '?'] {
		return sum_success && success_owned
	}
	mut fallback_owned, mut fallback_types := ownership_clone_prescan_branch(owned_locals, local_types)
	result_owned := tc.ownership_prescan_branch_tail_for_owned_calls(tc.a.child(&node, 1), mut fallback_owned, mut fallback_types)
	branch_owned := [owned_locals, fallback_owned]
	branch_types := [local_types, fallback_types]
	tc.ownership_prescan_merge_branch_states(branch_owned, branch_types, mut owned_locals, mut local_types)
	return (sum_success && success_owned) || result_owned
}

fn (mut tc TypeChecker) ownership_prescan_branch_tail_for_owned_calls(branch_id flat.NodeId, mut branch_owned_locals map[string]bool, mut branch_local_types map[string]Type) bool {
	if !tc.valid_node_id(branch_id) {
		return false
	}
	node := tc.a.nodes[int(branch_id)]
	if node.kind == .block {
		if node.children_count == 0 {
			return false
		}
		last_idx := node.children_count - 1
		for i in 0 .. last_idx {
			tc.ownership_prescan_node_for_owned_calls(tc.a.child(&node, i), mut branch_owned_locals, mut branch_local_types)
		}
		return tc.ownership_prescan_expr_for_owned_calls(tc.branch_tail_expr_id(branch_id), mut branch_owned_locals, mut branch_local_types)
	}
	if node.kind == .match_branch {
		body_start := if node.value == 'else' { 0 } else { node.value.int() }
		if node.children_count <= body_start {
			return false
		}
		last_idx := node.children_count - 1
		for i in body_start .. last_idx {
			tc.ownership_prescan_node_for_owned_calls(tc.a.child(&node, i), mut branch_owned_locals, mut branch_local_types)
		}
		return tc.ownership_prescan_expr_for_owned_calls(tc.branch_tail_expr_id(branch_id), mut branch_owned_locals, mut branch_local_types)
	}
	return tc.ownership_prescan_expr_for_owned_calls(branch_id, mut branch_owned_locals, mut branch_local_types)
}

fn (mut tc TypeChecker) ownership_prescan_collapsed_field_arg(node flat.Node, info CallInfo, arg_node flat.Node, arg_id flat.NodeId, mut owned_locals map[string]bool, mut local_types map[string]Type) {
	field_name := arg_node.value
	arg_owned := tc.ownership_prescan_expr_for_owned_calls(arg_id, mut owned_locals, mut local_types)
	if field_name.len == 0 || info.name.len == 0 {
		if arg_owned {
			tc.ownership_prescan_consume_local(arg_id, mut owned_locals)
		}
		return
	}
	param_idx := tc.ownership_call_collapsed_struct_decl_param_idx(node, info)
	if param_idx < 0 {
		if arg_owned {
			tc.ownership_prescan_consume_local(arg_id, mut owned_locals)
		}
		return
	}
	suffix := tc.ownership_collapsed_field_suffix(node, info, field_name)
	if arg_owned {
		arg_name := tc.ownership_expr_ident_name(arg_id)
		arg_type := if arg_name.len > 0 {
			local_types[arg_name] or { tc.resolve_type(arg_id) }
		} else {
			tc.resolve_type(arg_id)
		}
		tc.ownership_add_fn_param_descendant(info.name, param_idx, suffix, arg_type.source_type_id())
		tc.ownership_prescan_consume_local(arg_id, mut owned_locals)
	}
	arg_name := tc.ownership_expr_ident_name(arg_id)
	if arg_name.len > 0 {
		tc.ownership_prescan_transfer_owned_descendants_to_param_with_suffix(arg_name, info.name, param_idx, suffix, mut owned_locals, local_types)
	}
}

fn (tc &TypeChecker) ownership_prescan_clone_receiver_type(id flat.NodeId, name string, local_types map[string]Type) ?Type {
	if typ := local_types[name] {
		return typ
	}
	// Before parallel body checking, p.name.clone() has only p's declared type.
	// Resolve its field path so the caller sees the same owned return slots.
	if tc.a.node(id).kind != .selector {
		return none
	}
	root, path := tc.ownership_projection_root_path(id)
	typ := local_types[root] or { return none }
	return tc.returned_receiver_projection_type(typ, path)
}

fn (mut tc TypeChecker) ownership_prescan_expr_is_owned_clone_call(id flat.NodeId, mut owned_locals map[string]bool, mut local_types map[string]Type) bool {
	call_id := tc.ownership_unwrap_expr(id)
	recv_id := tc.ownership_clone_receiver_id(call_id)
	if !tc.valid_node_id(recv_id) {
		return false
	}
	_ = tc.ownership_prescan_expr_for_owned_calls(recv_id, mut owned_locals, mut local_types)
	recv_name := tc.ownership_expr_ident_name(recv_id)
	if recv_name.len > 0 && recv_name in owned_locals {
		return true
	}
	// Return summaries are collected before the parameter scopes exist. Resolve
	// declared clone methods through the prescan's local types instead of relying
	// on a scope-dependent call type. Raw collection methods need their semantic
	// receiver type, since their declarations return the untyped array/map header.
	// Under `-ownership`, recognize clones for return summaries without changing
	// what a parameter receives (#33794).
	if tc.autofree_mode || tc.ownership_state().prescan_return_expr {
		if info := tc.ownership_prescan_call_info(tc.a.nodes[int(call_id)], local_types) {
			if info.name !in ['array.clone', 'map.clone'] {
				return tc.ownership_type_requires_destruction(info.return_type)
			}
		}
		if recv_type := tc.ownership_prescan_clone_receiver_type(recv_id, recv_name, local_types) {
			clean := unalias_and_unwrap_pointer_type(recv_type)
			if clean is Array || clean is ArrayFixed || clean is Map || clean is String {
				return true
			}
			if tc.type_has_compiler_default_clone(clean) {
				return tc.ownership_type_requires_destruction(clean)
			}
		}
	}
	return tc.ownership_type_requires_destruction(tc.resolve_type(call_id))
}

// Filter and map are lowered to a new array rather than a declared function. Account
// for that owner while return summaries are collected, before parameter scopes exist.
fn (mut tc TypeChecker) ownership_prescan_expr_is_owned_filter_or_map_call(id flat.NodeId, mut owned_locals map[string]bool, mut local_types map[string]Type) bool {
	if !tc.autofree_mode {
		return false
	}
	call_id := tc.ownership_unwrap_expr(id)
	mut recv_id := tc.ownership_filter_receiver_id(call_id)
	if !tc.valid_node_id(recv_id) {
		recv_id = tc.ownership_array_method_receiver_id(call_id, 'map')
		if !tc.valid_node_id(recv_id) {
			return false
		}
		recv_type := local_types[tc.ownership_expr_ident_name(recv_id)] or {
			tc.resolve_type(recv_id)
		}
		// Bodies may be prescanned before their expressions are resolved. Only a
		// returned map result affects the summary, and it has the declared result type.
		mut result_type := tc.resolve_type(call_id)
		if result_type is Unknown {
			declared := unalias_type(tc.fn_ret_types[tc.ownership_state().cur_fn] or {
				result_type
			})
			result_type = if declared is OptionType {
				declared.base_type
			} else if declared is ResultType {
				declared.base_type
			} else {
				declared
			}
		}
		if !tc.ownership_map_call_is_owned(call_id, recv_type, result_type) {
			return false
		}
	} else {
		recv_name := tc.ownership_expr_ident_name(recv_id)
		recv_type := local_types[recv_name] or { tc.resolve_type(recv_id) }
		if !tc.ownership_type_uses_builtin_filter(recv_type) {
			return false
		}
	}
	_ = tc.ownership_prescan_expr_for_owned_calls(recv_id, mut owned_locals, mut local_types)
	node := tc.a.nodes[int(call_id)]
	for i in 1 .. node.children_count {
		_ = tc.ownership_prescan_expr_for_owned_calls(tc.call_arg_value(tc.a.child(&node, i)), mut owned_locals, mut local_types)
	}
	return true
}

fn (mut tc TypeChecker) ownership_prescan_call_for_owned_calls(id flat.NodeId, node flat.Node, sum_success_only bool, mut owned_locals map[string]bool, mut local_types map[string]Type) bool {
	if tc.ownership_expr_is_to_owned_call(id) {
		return true
	}
	if tc.ownership_prescan_expr_is_owned_filter_or_map_call(id, mut owned_locals, mut local_types) {
		return true
	}
	if tc.ownership_prescan_expr_is_owned_clone_call(id, mut owned_locals, mut local_types) {
		return true
	}
	if tc.ownership_prescan_array_element_method_for_owned_calls(id, mut owned_locals, mut local_types) {
		return true
	}
	info := tc.ownership_prescan_call_info(node, local_types) or {
		fn_node := tc.a.child_node(&node, 0)
		if fn_node.kind == .selector && fn_node.children_count > 0 {
			_ := tc.ownership_prescan_expr_for_owned_calls(tc.a.child(fn_node, 0), mut owned_locals, mut local_types)
		}
		for i in 1 .. node.children_count {
			_ := tc.ownership_prescan_expr_for_owned_calls(tc.call_arg_value(tc.a.child(&node, i)), mut owned_locals, mut local_types)
		}
		return false
	}
	mut returns_owned := info.name in tc.ownership_state().ownership_fns
		|| tc.ownership_interface_method_returns_owned(info.name)
	if tc.ownership_array_call_borrows_inputs(node, info) {
		// Nested calls still have their own ownership effects.
		callee := tc.a.child_node(&node, 0)
		_ = tc.ownership_prescan_expr_for_owned_calls(tc.a.child(callee, 0), mut owned_locals, mut local_types)
		_ = tc.ownership_prescan_expr_for_owned_calls(tc.call_arg_value(tc.a.child(&node, 1)), mut owned_locals, mut local_types)
		return returns_owned
	}
	return_param_idxs := tc.ownership_state().ownership_fn_returns_param[info.name] or { []int{} }
	arg_shift := tc.ownership_call_arg_shift(node, info)
	if info.has_receiver && node.children_count > 0 && info.params.len > 0 {
		fn_node := tc.a.child_node(&node, 0)
		if fn_node.kind == .selector && fn_node.children_count > 0 {
			recv_id := tc.a.child(fn_node, 0)
			recv_owned := tc.ownership_prescan_expr_for_owned_calls(recv_id, mut owned_locals, mut local_types)
			if 0 in return_param_idxs && recv_owned {
				returns_owned = true
			}
			if (recv_owned || owned_locals.len > 0) && info.params[0] !is Pointer
				&& !tc.ownership_method_keeps_receiver(fn_node.value)
				&& !tc.ownership_array_builtin_keeps_receiver(recv_id, fn_node.value)
				&& !tc.ownership_map_builtin_keeps_receiver(recv_id, fn_node.value)
				&& !tc.ownership_string_builtin_keeps_receiver(recv_id, fn_node.value) {
				recv_name := tc.ownership_expr_ident_name(recv_id)
				if recv_owned {
					tc.ownership_mark_fn_param_owned(info.name, 0)
					if recv_name.len > 0 {
						owned_locals.delete(recv_name)
					}
				}
				if recv_name.len > 0 && owned_locals.len > 0 {
					tc.ownership_prescan_transfer_owned_descendants_to_param(recv_name, info.name, 0, mut owned_locals, local_types)
				}
			}
		}
	}
	for i in 1 .. node.children_count {
		arg_node := tc.a.child_node(&node, i)
		arg_value_id := tc.call_arg_value(tc.a.child(&node, i))
		arg_id := tc.spread_arg_value(arg_value_id) or { arg_value_id }
		if arg_node.kind == .field_init {
			tc.ownership_prescan_collapsed_field_arg(node, info, arg_node, arg_id, mut owned_locals, mut local_types)
			continue
		}
		param_idx := tc.ownership_call_arg_decl_param_idx(info, i)
		type_param_idx := param_idx + arg_shift
		variadic_elem_idx := tc.ownership_call_arg_variadic_elem_idx(info, type_param_idx, arg_value_id)
		target_param_idx := tc.ownership_call_arg_variadic_decl_param_idx(param_idx, variadic_elem_idx)
		target_suffix := ownership_call_arg_variadic_suffix(variadic_elem_idx)
		expected := tc.ownership_call_arg_expected_type(info, type_param_idx, variadic_elem_idx)
		if tc.ownership_standard_arg_is_borrowed(info.name, param_idx, expected) {
			continue
		}
		if tc.ownership_builtin_string_arg_escapes(info.name, param_idx, expected) {
			// The return can take this buffer even when every caller supplies a view or literal.
			tc.ownership_mark_fn_param_owned(info.name, param_idx)
		}
		if expected !is Void && expected !is Pointer
			&& tc.ownership_expr_borrows_storage(arg_id) {
			continue
		}
		if tc.ownership_call_arg_reads_receiver_storage(node, info, arg_id, expected) {
			continue
		}
		if expected !is Void && expected !is Pointer && !tc.ownership_expr_is_borrow(arg_id)
			&& tc.ownership_prescan_param_aggregate_literal_descendants(info.name, target_param_idx, target_suffix, arg_id, mut owned_locals, mut local_types) {
			continue
		}
		arg_owned := tc.ownership_prescan_expr_for_owned_calls(arg_id, mut owned_locals, mut local_types)
		if param_idx in return_param_idxs && arg_owned {
			returns_owned = true
		}
		if !arg_owned || expected is Void {
			if owned_locals.len > 0 && expected !is Void && expected !is Pointer
				&& !tc.ownership_expr_is_borrow(arg_id) {
				arg_name := tc.ownership_expr_ident_name(arg_id)
				if arg_name.len > 0 {
					tc.ownership_prescan_transfer_owned_descendants_to_param_with_suffix(arg_name, info.name, target_param_idx, target_suffix, mut owned_locals, local_types)
				}
			}
			continue
		}
		if expected is Pointer || tc.ownership_expr_is_borrow(arg_id) {
			continue
		}
		if info.name.len > 0 {
			if variadic_elem_idx >= 0 {
				arg_name := tc.ownership_expr_ident_name(arg_id)
				arg_type := if arg_name.len > 0 {
					local_types[arg_name] or { tc.resolve_type(arg_id) }
				} else {
					tc.resolve_type(arg_id)
				}
				tc.ownership_add_fn_param_descendant(info.name, target_param_idx, target_suffix, arg_type.source_type_id())
			} else {
				tc.ownership_mark_fn_param_owned(info.name, param_idx)
			}
		}
		tc.ownership_prescan_consume_local(arg_id, mut owned_locals)
		arg_name := tc.ownership_expr_ident_name(arg_id)
		if arg_name.len > 0 {
			tc.ownership_prescan_transfer_owned_descendants_to_param_with_suffix(arg_name, info.name, target_param_idx, target_suffix, mut owned_locals, local_types)
		}
	}
	// Unwrapping a Result container does not transfer its error allocation to
	// a borrowed-only sum payload. Use the callee's actual return obligations.
	if sum_success_only && tc.sum_escape_has_pointer_variant(sum_escape_success_type(info.return_type)) {
		return returns_owned
	}
	return returns_owned || tc.ownership_type_is_owned(tc.resolve_type(id))
}

fn (mut tc TypeChecker) ownership_prescan_array_element_method_for_owned_calls(id flat.NodeId, mut owned_locals map[string]bool, mut local_types map[string]Type) bool {
	call_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(call_id) {
		return false
	}
	node := tc.a.nodes[int(call_id)]
	if node.kind != .call || node.children_count == 0 {
		return false
	}
	fn_node := tc.a.child_node(&node, 0)
	if fn_node.kind != .selector || fn_node.children_count == 0 {
		return false
	}
	method := fn_node.value
	if method !in ['first', 'last', 'pop', 'pop_left'] {
		return false
	}
	recv_id := tc.a.child(fn_node, 0)
	if _ := tc.ownership_cloned_array_accessor_elem_type(recv_id, method) {
		return true
	}
	autofree_removal := tc.ownership_autofree_array_removal(id)
	array_name := tc.ownership_expr_ident_name(recv_id)
	if array_name.len == 0 {
		return autofree_removal
	}
	mut owned := autofree_removal
	for source_key in ownership_prescan_array_element_method_source_keys(array_name, method, owned_locals) {
		if source_key in owned_locals {
			owned_locals.delete(source_key)
			owned = true
		}
		for source_name in ownership_prescan_owned_descendant_names(source_key, owned_locals) {
			owned_locals.delete(source_name)
			local_types.delete(source_name)
			owned = true
		}
	}
	return owned
}

fn ownership_prescan_array_element_method_source_keys(array_name string, method string, owned_locals map[string]bool) []string {
	match method {
		'first', 'pop_left' {
			return ['${array_name}[0]']
		}
		'last', 'pop' {
			dynamic_key := '${array_name}[*]'
			if dynamic_key in owned_locals
				|| ownership_prescan_owned_descendant_names(dynamic_key, owned_locals).len > 0 {
				return [dynamic_key]
			}
			mut max_idx := -1
			for name, _ in owned_locals {
				if idx := ownership_prescan_array_concrete_index(name, array_name) {
					if idx > max_idx {
						max_idx = idx
					}
				}
			}
			if max_idx >= 0 {
				return ['${array_name}[${max_idx}]']
			}
		}
		else {}
	}

	return []string{}
}

fn ownership_prescan_array_concrete_index(name string, array_name string) ?int {
	prefix := '${array_name}['
	if !name.starts_with(prefix) {
		return none
	}
	rest := name[prefix.len..]
	close_idx := rest.index(']') or { return none }
	idx_part := rest[..close_idx]
	if !idx_part.is_int() {
		return none
	}
	return idx_part.int()
}

// ownership_prescan_field_chain_type is the type of `a.b.c` or `a.b[i]`, where `a` is a
// local that the prescan has a type for.
fn (tc &TypeChecker) ownership_prescan_field_chain_type(id flat.NodeId, local_types map[string]Type) ?Type {
	if !tc.autofree_mode || !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind == .ident {
		return local_types[node.value] or { return none }
	}
	// An element of an array or a map (`t.names[key]`) has the element type of the
	// container.
	if node.kind == .index && node.children_count == 2 && node.value != 'range'
		&& tc.a.child_node(node, 1).kind != .range {
		container := tc.ownership_prescan_field_chain_type(tc.a.child(node, 0), local_types)?
		clean_container := unalias_type(unwrap_all_pointers(container))
		if clean_container is Array {
			return clean_container.elem_type
		}
		if clean_container is ArrayFixed {
			return clean_container.elem_type
		}
		if clean_container is Map {
			return clean_container.value_type
		}
		return none
	}
	if node.kind != .selector || node.children_count != 1 {
		return none
	}
	base := tc.ownership_prescan_field_chain_type(tc.a.child(node, 0), local_types)?
	clean := unalias_type(unwrap_all_pointers(base))
	if clean !is Struct {
		return none
	}
	return tc.struct_field_type(clean.source_type_id(), node.value)
}

// ownership_prescan_call_result_type is the result type of the call `id`, which the prescan
// resolves from the callee's declaration, because the body is not checked yet.
fn (mut tc TypeChecker) ownership_prescan_call_result_type(id flat.NodeId, local_types map[string]Type) ?Type {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return none
	}
	node := tc.a.node(clean_id)
	if node.kind != .call {
		return none
	}
	info := tc.ownership_prescan_call_info(*node, local_types)?
	if info.return_type is Unknown || info.return_type is Void {
		return none
	}
	return info.return_type
}

fn (mut tc TypeChecker) ownership_prescan_call_info(node flat.Node, local_types map[string]Type) ?CallInfo {
	if node.children_count == 0 {
		return none
	}
	fn_node := tc.a.child_node(&node, 0)
	match fn_node.kind {
		.ident {
			if mapped := tc.ownership_state().ownership_fn_value_vars[fn_node.value] {
				if info := tc.ownership_fn_literal_call_info(mapped) {
					tc.ownership_record_return_dependency(info.name)
					return info
				}
				if mapped in tc.fn_ret_types {
					info := tc.call_info(mapped, false)
					tc.ownership_record_return_dependency(info.name)
					return info
				}
			}
			qname := tc.qualify_fn_name(fn_node.value)
			if qname in tc.fn_ret_types {
				info := tc.call_info(qname, false)
				tc.ownership_record_return_dependency(info.name)
				return info
			}
			if fn_node.value in tc.fn_ret_types {
				info := tc.call_info(fn_node.value, false)
				tc.ownership_record_return_dependency(info.name)
				return info
			}
		}
		.selector {
			if fn_node.children_count == 0 {
				return none
			}
			base_node := tc.a.child_node(fn_node, 0)
			if base_node.kind != .ident {
				// Literal and other already-typed receivers also have declared methods.
				// Their return summaries must be available before parallel body checking.
				// A field of a local (`o.table.f()`) is typed from the local.
				// A method of a call result (`c.name().sql()`) has the result type of the
				// inner call as its receiver type.
				recv_type := tc.ownership_prescan_call_result_type(tc.a.child(fn_node, 0),
					local_types) or {
					tc.ownership_prescan_field_chain_type(tc.a.child(fn_node, 0), local_types) or {
						tc.resolve_type(tc.a.child(fn_node, 0))
					}
				}
				for mname in receiver_method_name_candidates(unwrap_pointer(recv_type), fn_node.value, tc.cur_module) {
					if mname in tc.fn_ret_types && tc.method_can_be_called_on_receiver(recv_type, fn_node.value, mname) {
						info := tc.call_info(mname, true)
						tc.ownership_record_return_dependency(info.name)
						return info
					}
				}
				return none
			}
			if resolved_mod := tc.resolve_import_alias(base_node.value) {
				mod_name := '${resolved_mod}.${fn_node.value}'
				if mod_name in tc.fn_ret_types {
					info := tc.call_info(mod_name, false)
					tc.ownership_record_return_dependency(info.name)
					return info
				}
			}
			if base_node.value == tc.cur_module {
				mod_name := '${tc.cur_module}.${fn_node.value}'
				if mod_name in tc.fn_ret_types {
					info := tc.call_info(mod_name, false)
					tc.ownership_record_return_dependency(info.name)
					return info
				}
			}
			qbase := tc.qualify_type_name(base_node.source_value_id())
			static_name := flat.encode_static_type_method_name(flat.source_type_name(qbase), fn_node.value)
			if static_name in tc.fn_ret_types && (qbase in tc.structs
				|| qbase in tc.enum_names || tc.sum_types.contains(qbase)
				|| qbase in tc.interface_names || tc.type_aliases.contains(qbase)) {
				info := tc.call_info(static_name, false)
				tc.ownership_record_return_dependency(info.name)
				return info
			}
			if recv_type := local_types[base_node.value] {
				for mname in receiver_method_name_candidates(unwrap_pointer(recv_type), fn_node.value, tc.cur_module) {
					if mname !in tc.fn_ret_types {
						continue
					}
					if !tc.method_can_be_called_on_receiver(recv_type, fn_node.value, mname) {
						continue
					}
					info := tc.call_info(mname, true)
					tc.ownership_record_return_dependency(info.name)
					return info
				}
			}
		}
		else {}
	}

	return none
}

fn (mut tc TypeChecker) ownership_record_return_dependency(callee_name string) {
	if !tc.ownership_return_record_calls || callee_name == '' {
		return
	}
	caller_idx := tc.ownership_return_current_item
	if caller_idx < 0 {
		return
	}
	callee_idx := tc.ownership_return_item_by_name[callee_name] or { return }
	tc.ownership_return_edges << (u64(callee_idx) << 32) | u64(caller_idx)
}

fn (tc &TypeChecker) ownership_call_arg_shift(node flat.Node, info CallInfo) int {
	ctx_count := if info.has_implicit_veb_ctx { 1 } else { 0 }
	if ctx_count == 0 {
		return 0
	}
	mut field_init_args := 0
	for i in 1 .. node.children_count {
		if tc.a.child_node(&node, i).kind == .field_init {
			field_init_args++
		}
	}
	collapsed := if field_init_args > 0 { 1 } else { 0 }
	recv_extra := if info.has_receiver { 1 } else { 0 }
	actual_count := node.children_count - 1 - field_init_args + collapsed + recv_extra
	if actual_count < info.params.len {
		return ctx_count
	}
	return 0
}

fn (tc &TypeChecker) ownership_call_arg_decl_param_idx(info CallInfo, child_idx int) int {
	return if info.has_receiver { child_idx } else { child_idx - 1 }
}

fn (tc &TypeChecker) ownership_call_arg_variadic_elem_idx(info CallInfo, type_param_idx int, arg_id flat.NodeId) int {
	if !info.is_variadic || info.params.len == 0 {
		return -1
	}
	variadic_param_idx := info.params.len - 1
	if type_param_idx < variadic_param_idx || tc.spread_arg_value(arg_id) != none {
		return -1
	}
	return type_param_idx - variadic_param_idx
}

fn (tc &TypeChecker) ownership_call_arg_variadic_decl_param_idx(param_idx int, elem_idx int) int {
	if elem_idx < 0 {
		return param_idx
	}
	return param_idx - elem_idx
}

fn ownership_call_arg_variadic_suffix(elem_idx int) string {
	if elem_idx < 0 {
		return ''
	}
	return '[${elem_idx}]'
}

fn (tc &TypeChecker) ownership_call_arg_expected_type(info CallInfo, type_param_idx int, elem_idx int) Type {
	if elem_idx >= 0 && info.params.len > 0 {
		variadic_raw := info.params[info.params.len - 1]
		if variadic_raw is Array {
			return array_elem_type(variadic_raw)
		}
	}
	if type_param_idx >= 0 && type_param_idx < info.params.len {
		return info.params[type_param_idx]
	}
	return Type(void_)
}

fn (tc &TypeChecker) ownership_call_collapsed_struct_decl_param_idx(node flat.Node, info CallInfo) int {
	if info.params.len == 0 {
		return -1
	}
	type_param_idx := tc.collapsed_call_arg_param_idx(node, info)
	if type_param_idx < 0 || type_param_idx >= info.params.len {
		return -1
	}
	target := tc.collapsed_call_arg_type(node, info) or { return -1 }
	_ := struct_type_from_type(unalias_and_unwrap_pointer_type(target)) or { return -1 }
	return type_param_idx - tc.ownership_call_arg_shift(node, info)
}

fn (tc &TypeChecker) ownership_collapsed_field_suffix(node flat.Node, info CallInfo, field_name string) string {
	variadic_elem_idx := tc.collapsed_call_arg_variadic_elem_idx(node, info)
	if variadic_elem_idx >= 0 {
		return '[${variadic_elem_idx}].${field_name}'
	}
	return '.${field_name}'
}

fn (tc &TypeChecker) ownership_prescan_consume_local(expr_id flat.NodeId, mut owned_locals map[string]bool) {
	if owned_locals.len == 0 {
		return
	}
	name := tc.ownership_expr_ident_name(expr_id)
	if name.len > 0 {
		owned_locals.delete(name)
	}
}

fn (tc &TypeChecker) ownership_prescan_transfer_owned_descendants(source_prefix string, target_prefix string, mut owned_locals map[string]bool, mut local_types map[string]Type) bool {
	if source_prefix == '' || target_prefix == '' || source_prefix == target_prefix {
		return false
	}
	mut moved_any := false
	for source_name in ownership_prescan_owned_descendant_names(source_prefix, owned_locals) {
		suffix := source_name[source_prefix.len..]
		target_name := target_prefix + suffix
		owned_locals.delete(source_name)
		owned_locals[target_name] = true
		local_types[target_name] = local_types[source_name] or { Type(String{}) }
		moved_any = true
	}
	return moved_any
}

fn (mut tc TypeChecker) ownership_prescan_transfer_owned_descendants_to_param(source_prefix string, fn_name string, param_idx int, mut owned_locals map[string]bool, local_types map[string]Type) bool {
	return tc.ownership_prescan_transfer_owned_descendants_to_param_with_suffix(source_prefix, fn_name, param_idx, '', mut owned_locals, local_types)
}

fn (mut tc TypeChecker) ownership_prescan_transfer_owned_descendants_to_param_with_suffix(source_prefix string, fn_name string, param_idx int, target_suffix string, mut owned_locals map[string]bool, local_types map[string]Type) bool {
	if source_prefix == '' || fn_name == '' || param_idx < 0 {
		return false
	}
	mut moved_any := false
	for source_name in ownership_prescan_owned_descendant_names(source_prefix, owned_locals) {
		suffix := source_name[source_prefix.len..]
		type_name_id := (local_types[source_name] or { Type(String{}) }).source_type_id()
		tc.ownership_add_fn_param_descendant(fn_name, param_idx, target_suffix + suffix, type_name_id)
		owned_locals.delete(source_name)
		moved_any = true
	}
	return moved_any
}

fn ownership_prescan_owned_descendant_names(prefix string, owned_locals map[string]bool) []string {
	if prefix == '' {
		return []string{}
	}
	mut names := []string{}
	for name, owned in owned_locals {
		if owned && ownership_storage_key_is_descendant(name, prefix) {
			names << name
		}
	}
	names.sort()
	return names
}

fn (tc &TypeChecker) ownership_prescan_has_owned_descendant(prefix string, owned_locals map[string]bool) bool {
	for name, owned in owned_locals {
		if owned && ownership_storage_key_is_descendant(name, prefix) {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) ownership_begin_fn(node flat.Node) {
	own_time_sw := time.new_stopwatch()
	defer {
		tc.ownership_time_ns += own_time_sw.elapsed().nanoseconds()
	}
	if tc.ownership_enter_nested_library_body() || tc.ownership_checks_suppressed() {
		return
	}
	mut st := tc.ownership_state()
	if tc.ownership_file_keeps_value_semantics(tc.ownership_fn_decl_file(node)) {
		// The body creates no owners, so it records no moves, borrows or drops. Only the
		// values it passes to owning callees are copied (ownership_copy_library_call_args).
		st.library_body_depth = 1
		if int(node.pos.id) in tc.a.source_files {
			st.library_file_ids[int(node.pos.id)] = true
		}
		return
	}
	fn_name := tc.ownership_fn_name(node)
	// Generic bindings and collected type metadata are stable within one body.
	st.drop_requirements = map[string]map[u64]bool{}
	st.frames << OwnershipFrame{
		cur_fn:          st.cur_fn
		owned_vars:      st.owned_vars.clone()
		owned_var_types: st.owned_var_types.clone()
		moved_vars:      st.moved_vars.clone()
		borrowed_vars:   st.borrowed_vars.clone()
		array_lengths:   st.array_lengths.clone()
		fn_value_vars:   st.ownership_fn_value_vars.clone()
		pointer_aliases: st.pointer_index_aliases.clone()
		scope_frames:    ownership_share_scope_frames(mut st.scope_frames)
		path_active:     st.path_active
	}
	st.cur_fn = fn_name
	st.own_drop_records()
	st.drop_return_counts[fn_name] = 0
	st.drop_propagation_counts[fn_name] = 0
	st.drop_loop_control_counts[fn_name] = 0
	st.drop_loop_iteration_counts[fn_name] = 0
	st.drop_scope_counts[fn_name] = 0
	st.owned_vars = map[string]flat.NodeId{}
	st.owned_var_types = flat.TypeTextBindings{}
	st.moved_vars = map[string]MovedVar{}
	st.borrowed_vars = map[string][]BorrowInfo{}
	st.array_lengths = map[string]int{}
	st.ownership_fn_value_vars = map[string]string{}
	st.pointer_index_aliases = map[string]string{}
	st.path_active = true
	for i in 0 .. node.children_count {
		child := tc.a.child_node(&node, i)
		if child.kind != .param || child.value.len == 0 {
			continue
		}
		key := '${fn_name}__param_${i}'
		child_type := tc.parse_type(child.typ)
		if tc.ownership_standard_arg_is_borrowed(fn_name, i, child_type) {
			continue
		}
		if !tc.autofree_mode
			&& (key in st.ownership_fn_params || tc.ownership_type_is_owned(child_type)) {
			tc.ownership_mark_owned(child.value, child_type, tc.a.child(&node, i))
		}
	}
	param_descs := st.ownership_fn_param_descs[fn_name] or { []OwnershipParamDescendant{} }
	for desc in param_descs {
		if desc.param_idx < 0 || desc.param_idx >= node.children_count {
			continue
		}
		child_id := tc.a.child(&node, desc.param_idx)
		child := tc.a.nodes[int(child_id)]
		if child.kind != .param || child.value.len == 0 {
			continue
		}
		tc.ownership_mark_owned_name(child.value + desc.suffix, desc.type_name, child_id)
	}
}

fn (mut tc TypeChecker) ownership_begin_fn_literal(id flat.NodeId, node flat.Node) {
	own_time_sw := time.new_stopwatch()
	defer {
		tc.ownership_time_ns += own_time_sw.elapsed().nanoseconds()
	}
	if tc.ownership_enter_nested_library_body() || tc.ownership_checks_suppressed() {
		return
	}
	mut st := tc.ownership_state()
	fn_name := ownership_fn_literal_name(st.cur_fn, id)
	captures, captured_pointer_aliases := tc.ownership_consume_fn_literal_captures(node, fn_name)
	st.frames << OwnershipFrame{
		cur_fn:          st.cur_fn
		owned_vars:      st.owned_vars.clone()
		owned_var_types: st.owned_var_types.clone()
		moved_vars:      st.moved_vars.clone()
		borrowed_vars:   st.borrowed_vars.clone()
		array_lengths:   st.array_lengths.clone()
		fn_value_vars:   st.ownership_fn_value_vars.clone()
		pointer_aliases: st.pointer_index_aliases.clone()
		scope_frames:    ownership_share_scope_frames(mut st.scope_frames)
		path_active:     st.path_active
	}
	st.cur_fn = fn_name
	st.own_drop_records()
	st.drop_return_counts[fn_name] = 0
	st.drop_propagation_counts[fn_name] = 0
	st.drop_loop_control_counts[fn_name] = 0
	st.drop_loop_iteration_counts[fn_name] = 0
	st.drop_scope_counts[fn_name] = 0
	st.owned_vars = map[string]flat.NodeId{}
	st.owned_var_types = flat.TypeTextBindings{}
	st.moved_vars = map[string]MovedVar{}
	st.borrowed_vars = map[string][]BorrowInfo{}
	st.array_lengths = map[string]int{}
	st.ownership_fn_value_vars = map[string]string{}
	st.pointer_index_aliases = captured_pointer_aliases.clone()
	st.path_active = true
	// Record the captured roots: their storage outlives this invocation, so a read
	// through them must not consume it.
	for i in 0 .. node.children_count {
		child := tc.a.child_node(&node, i)
		if child.kind == .ident && child.value.len > 0 {
			st.closure_captures['${fn_name}\x01${child.value}'] = true
		}
	}
	// An autofree invocation borrows its closure's captured state. Only locals
	// created by this call may be destroyed when it returns.
	if !tc.autofree_mode {
		for capture in captures {
			tc.ownership_mark_owned_name(capture.name, capture.type_name, capture.pos)
		}
	}
	mut param_idx := 0
	for i in 0 .. node.children_count {
		child := tc.a.child_node(&node, i)
		if child.kind != .param || child.value.len == 0 {
			continue
		}
		child_type := tc.parse_type(child.typ)
		key := '${fn_name}__param_${param_idx}'
		if !tc.autofree_mode
			&& (key in st.ownership_fn_params || tc.ownership_type_is_owned(child_type)) {
			tc.ownership_mark_owned(child.value, child_type, tc.a.child(&node, i))
		}
		param_idx++
	}
}

fn (mut tc TypeChecker) ownership_consume_fn_literal_captures(node flat.Node, fn_name string) ([]OwnershipCaptureBinding, map[string]string) {
	mut captures := []OwnershipCaptureBinding{}
	mut pointer_aliases := map[string]string{}
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		child := tc.a.nodes[int(child_id)]
		if child.kind != .ident || child.value.len == 0 {
			continue
		}
		if target := tc.ownership_state().pointer_index_aliases[child.value] {
			pointer_aliases[child.value] = target
		}
		// A captured thread handle is copied into the closure, which joins it.
		tc.ownership_release_captured_thread_handle(child.value)
		captures << tc.ownership_consume_fn_literal_capture(child.value, fn_name, child_id)
	}
	return captures, pointer_aliases
}

fn (mut tc TypeChecker) ownership_consume_fn_literal_capture(name string, fn_name string, pos flat.NodeId) []OwnershipCaptureBinding {
	mut captures := []OwnershipCaptureBinding{}
	st := tc.ownership_state()
	source_type := tc.resolve_type(pos)
	owned_root := name in st.owned_vars || name in st.moved_vars
		|| tc.ownership_type_is_owned(source_type)
	mut names := []string{}
	if owned_root {
		names << name
	}
	names << tc.ownership_owned_descendant_names(name)
	// A loop view or `mut` guard view binding (or a local that inherited one through a
	// smartcast) shares the heap box its container still drops. Capturing it copies
	// that box into the closure context, so the capture is cloned or rejected like
	// any other copy of borrowed storage, and nothing moves.
	if tc.ownership_expr_is_shared_view_binding(pos) {
		tc.ownership_borrowed_projection_action(pos, pos)
		return captures
	}
	// `-autofree` keeps V's aliasing semantics: the local stays usable after the
	// closure is made, and releasing the closure frees its context. Give the context
	// its own copy, whether or not the local owns its value, and move nothing.
	// A capture of the enclosing closure stays owned by that closure's context across
	// its calls, so a nested closure gets its own copy instead of moving it out.
	if ((tc.autofree_mode && !tc.ownership_cur_fn_is_manualfree())
		|| tc.ownership_name_is_closure_capture(name))
		&& tc.ownership_autofree_clone_capture(pos, source_type) {
		for source_name in names {
			captures << OwnershipCaptureBinding{
				name:      source_name
				type_name: tc.ownership_type_name_for_var(source_name)
				pos:       pos
			}
		}
		return captures
	}
	// A capture transfers one subtree. Check every source before recording moves so that
	// its root and descendants cannot conflict with transfers from this same capture.
	for source_name in names {
		if !tc.ownership_can_move_var(source_name, fn_name, pos) {
			return captures
		}
	}
	if owned_root {
		if name !in st.owned_vars {
			tc.ownership_mark_owned(name, source_type, pos)
		}
		tc.ownership_reject_global_move(name, pos, fn_name, false)
	}
	for source_name in names {
		captures << OwnershipCaptureBinding{
			name:      source_name
			type_name: tc.ownership_type_name_for_var(source_name)
			pos:       pos
		}
		tc.ownership_record_var_move(source_name, fn_name, pos, false, '', true)
	}
	return captures
}

// ownership_autofree_clone_capture marks the capture at `pos` to be copied into the
// closure context. Types without a usable clone still move. A sum with a pointer variant
// is copied too: its clone copies the value that the variant points to when the sum owns it.
fn (mut tc TypeChecker) ownership_autofree_clone_capture(pos flat.NodeId, typ Type) bool {
	if !tc.ownership_type_requires_destruction(typ) {
		return false
	}
	if _ := tc.ownership_borrowed_copy_missing_clone(pos, typ) {
		return false
	}
	// A type with its own `free()`, directly, in a field or behind an owned sum pointer, is
	// only cloned with its own `clone()`: a compiler-default clone would copy its resource
	// handle, and both owners would release it. Without one the capture keeps moving, so
	// only one owner frees it.
	mut seen := map[u64]bool{}
	if _ := tc.ownership_default_clone_missing_method_inner(typ, true, mut seen) {
		return false
	}
	tc.ownership_state().borrowed_projection_actions[int(pos)] = .clone_value
	return true
}

fn ownership_fn_literal_name(cur_fn string, id flat.NodeId) string {
	return '${cur_fn}__fn_literal_${int(id)}'
}

// ownership_fn_literal_node returns the fn literal or lambda that `fn_name` names,
// or none when `fn_name` belongs to a regular function.
fn (tc &TypeChecker) ownership_fn_literal_node(fn_name string) ?flat.Node {
	suffix := if fn_name.contains('__fn_literal_') {
		'__fn_literal_'
	} else if fn_name.contains('__lambda_') {
		'__lambda_'
	} else {
		return none
	}
	text := fn_name.all_after_last(suffix)
	if text.len == 0 {
		return none
	}
	for b in text.bytes() {
		if b < `0` || b > `9` {
			return none
		}
	}
	id := flat.NodeId(text.int())
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind !in [.fn_literal, .lambda_expr] {
		return none
	}
	return *node
}

// ownership_fn_literal_cleanup_name retains the checked identity of an autofree
// literal, including literals nested in another lifted function.
pub fn (tc &TypeChecker) ownership_fn_literal_cleanup_name(id flat.NodeId, enclosing_fn string, module_name string) string {
	if tc.ownership == unsafe { nil } || !tc.autofree_mode {
		return ''
	}
	parent_name := ownership_qualify_fn_decl_name(module_name, enclosing_fn)
	return ownership_fn_literal_name(tc.fn_ownership_names[parent_name] or { parent_name }, id)
}

// ownership_report_prescan_no_convergence turns a fixed point that exceeded
// ownership_prescan_max_rounds into a compile error on the function still changing.
// Its result state is not trustworthy at that point, so continuing would risk
// emitting destructor calls at the wrong places; failing is the safer outcome.
//
// The report is unfiltered on purpose. `should_diagnose` drops nodes without a valid
// position, and a function that is still changing can well be a builtin or prelude
// declaration, so a filtered error would be silently swallowed for exactly the inputs
// most likely to hit the bound.
fn (mut tc TypeChecker) ownership_report_prescan_no_convergence(item OwnershipFnScanItem, rounds int, what string) {
	saved_file := tc.cur_file
	saved_module := tc.cur_module
	tc.cur_file = item.file
	tc.cur_module = item.module
	tc.record_error_unfiltered(.compile_error, '${what} did not converge for `${item.name}` after ${rounds - 1} rounds; this is a compiler bug, please report it', flat.NodeId(item.idx))
	tc.cur_file = saved_file
	tc.cur_module = saved_module
}

// ownership_lambda_name derives the ownership identity of a lambda from the
// enclosing function name and the lambda's flat-AST NodeId. Semantic identity
// must key on NodeId, never on presentation position (`node.pos`), so this must
// be the single source of the name at both the registration and lookup sites.
fn ownership_lambda_name(cur_fn string, id flat.NodeId) string {
	return '${cur_fn}__lambda_${int(id)}'
}

fn (mut tc TypeChecker) ownership_begin_lambda_expr(id flat.NodeId, node flat.Node) {
	own_time_sw := time.new_stopwatch()
	defer {
		tc.ownership_time_ns += own_time_sw.elapsed().nanoseconds()
	}
	if tc.ownership_enter_nested_library_body() || tc.ownership_checks_suppressed() {
		return
	}
	mut st := tc.ownership_state()
	fn_name := ownership_lambda_name(st.cur_fn, id)
	captures, captured_pointer_aliases := tc.ownership_consume_lambda_captures(node, fn_name)
	st.frames << OwnershipFrame{
		cur_fn:          st.cur_fn
		owned_vars:      st.owned_vars.clone()
		owned_var_types: st.owned_var_types.clone()
		moved_vars:      st.moved_vars.clone()
		borrowed_vars:   st.borrowed_vars.clone()
		array_lengths:   st.array_lengths.clone()
		fn_value_vars:   st.ownership_fn_value_vars.clone()
		pointer_aliases: st.pointer_index_aliases.clone()
		scope_frames:    ownership_share_scope_frames(mut st.scope_frames)
		path_active:     st.path_active
	}
	st.cur_fn = fn_name
	st.owned_vars = map[string]flat.NodeId{}
	st.owned_var_types = flat.TypeTextBindings{}
	st.moved_vars = map[string]MovedVar{}
	st.borrowed_vars = map[string][]BorrowInfo{}
	st.array_lengths = map[string]int{}
	st.ownership_fn_value_vars = map[string]string{}
	st.pointer_index_aliases = captured_pointer_aliases.clone()
	st.path_active = true
	for capture in captures {
		tc.ownership_mark_owned_name(capture.name, capture.type_name, capture.pos)
	}
}

fn (mut tc TypeChecker) ownership_consume_lambda_captures(node flat.Node, fn_name string) ([]OwnershipCaptureBinding, map[string]string) {
	if node.children_count == 0 {
		return []OwnershipCaptureBinding{}, map[string]string{}
	}
	mut params := map[string]bool{}
	for i in 0 .. node.children_count - 1 {
		child := tc.a.child_node(&node, i)
		if child.kind == .ident && child.value.len > 0 {
			params[child.value] = true
		}
	}
	body_id := tc.a.child(&node, node.children_count - 1)
	mut names := map[string]flat.NodeId{}
	tc.ownership_collect_lambda_capture_names(body_id, params, mut names)
	mut captures := []OwnershipCaptureBinding{}
	mut pointer_aliases := map[string]string{}
	mut sorted_names := names.keys()
	sorted_names.sort()
	for name in sorted_names {
		if target := tc.ownership_state().pointer_index_aliases[name] {
			pointer_aliases[name] = target
		}
		captures << tc.ownership_consume_fn_literal_capture(name, fn_name, names[name])
	}
	return captures, pointer_aliases
}

fn (mut tc TypeChecker) ownership_collect_lambda_capture_names(id flat.NodeId, locals map[string]bool, mut names map[string]flat.NodeId) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.ident {
			if node.value.len > 0 && node.value !in locals {
				names[node.value] = id
			}
			return
		}
		.block {
			tc.ownership_collect_lambda_capture_sequence(node, 0, locals, mut names)
			return
		}
		.decl_assign {
			mut local_scope := locals.clone()
			tc.ownership_collect_lambda_decl_assign_captures(node, mut local_scope, mut names)
			return
		}
		.for_in_stmt {
			tc.ownership_collect_lambda_for_in_captures(node, locals, mut names)
			return
		}
		.for_stmt {
			tc.ownership_collect_lambda_for_captures(node, locals, mut names)
			return
		}
		.if_expr {
			tc.ownership_collect_lambda_if_captures(node, locals, mut names)
			return
		}
		.match_stmt {
			tc.ownership_collect_lambda_match_captures(node, locals, mut names)
			return
		}
		.fn_literal, .lambda_expr {
			return
		}
		.call {
			if node.children_count > 0 {
				callee_id := tc.a.child(&node, 0)
				callee := if tc.valid_node_id(callee_id) {
					tc.a.nodes[int(callee_id)]
				} else {
					flat.Node{}
				}
				if callee.kind == .selector && callee.children_count > 0 {
					tc.ownership_collect_lambda_capture_names(tc.a.child(callee, 0), locals, mut names)
				}
			}
			for i in 1 .. node.children_count {
				tc.ownership_collect_lambda_capture_names(tc.a.child(&node, i), locals, mut names)
			}
			return
		}
		.selector {
			if node.children_count > 0 {
				tc.ownership_collect_lambda_capture_names(tc.a.child(&node, 0), locals, mut names)
			}
			return
		}
		else {}
	}

	for i in 0 .. node.children_count {
		tc.ownership_collect_lambda_capture_names(tc.a.child(&node, i), locals, mut names)
	}
}

fn (mut tc TypeChecker) ownership_collect_lambda_capture_sequence(node flat.Node, start int, locals map[string]bool, mut names map[string]flat.NodeId) {
	mut local_scope := locals.clone()
	for i in start .. node.children_count {
		tc.ownership_collect_lambda_capture_stmt(tc.a.child(&node, i), mut local_scope, mut names)
	}
}

fn (mut tc TypeChecker) ownership_collect_lambda_capture_stmt(id flat.NodeId, mut locals map[string]bool, mut names map[string]flat.NodeId) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.decl_assign {
			tc.ownership_collect_lambda_decl_assign_captures(node, mut locals, mut names)
		}
		.for_in_stmt {
			tc.ownership_collect_lambda_for_in_captures(node, locals, mut names)
		}
		.for_stmt {
			tc.ownership_collect_lambda_for_captures(node, locals, mut names)
		}
		else {
			tc.ownership_collect_lambda_capture_names(id, locals, mut names)
		}
	}
}

fn (mut tc TypeChecker) ownership_collect_lambda_match_captures(node flat.Node, locals map[string]bool, mut names map[string]flat.NodeId) {
	if node.children_count == 0 {
		return
	}
	tc.ownership_collect_lambda_capture_names(tc.a.child(&node, 0), locals, mut names)
	for i in 1 .. node.children_count {
		branch_id := tc.a.child(&node, i)
		if !tc.valid_node_id(branch_id) {
			continue
		}
		branch := tc.a.nodes[int(branch_id)]
		if branch.kind != .match_branch {
			tc.ownership_collect_lambda_capture_names(branch_id, locals, mut names)
			continue
		}
		body_start := if branch.value == 'else' { 0 } else { branch.value.int() }
		for j in 0 .. body_start {
			tc.ownership_collect_lambda_capture_names(tc.a.child(&branch, j), locals, mut names)
		}
		mut branch_scope := locals.clone()
		for j in body_start .. branch.children_count {
			tc.ownership_collect_lambda_capture_stmt(tc.a.child(&branch, j), mut branch_scope, mut names)
		}
	}
}

fn (mut tc TypeChecker) ownership_collect_lambda_if_captures(node flat.Node, locals map[string]bool, mut names map[string]flat.NodeId) {
	if node.children_count == 0 {
		return
	}
	cond_id := tc.a.child(&node, 0)
	mut then_scope := locals.clone()
	tc.ownership_collect_lambda_condition_captures(cond_id, locals, mut then_scope, mut names)
	if node.children_count > 1 {
		tc.ownership_collect_lambda_capture_names(tc.a.child(&node, 1), then_scope, mut names)
	}
	if node.children_count > 2 {
		tc.ownership_collect_lambda_capture_names(tc.a.child(&node, 2), locals, mut names)
	}
}

fn (mut tc TypeChecker) ownership_collect_lambda_condition_captures(id flat.NodeId, locals map[string]bool, mut then_scope map[string]bool, mut names map[string]flat.NodeId) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .decl_assign {
		mut cond_scope := locals.clone()
		tc.ownership_collect_lambda_decl_assign_captures(node, mut cond_scope, mut names)
		for name, _ in cond_scope {
			if name !in locals {
				then_scope[name] = true
			}
		}
		return
	}
	if node.kind == .infix && node.op == .logical_and && node.children_count >= 2 {
		mut lhs_scope := locals.clone()
		tc.ownership_collect_lambda_condition_captures(tc.a.child(&node, 0), locals, mut lhs_scope, mut names)
		for name, _ in lhs_scope {
			if name !in locals {
				then_scope[name] = true
			}
		}
		tc.ownership_collect_lambda_condition_captures(tc.a.child(&node, 1), lhs_scope, mut then_scope, mut names)
		return
	}
	tc.ownership_collect_lambda_capture_names(id, locals, mut names)
}

fn (mut tc TypeChecker) ownership_collect_lambda_decl_assign_captures(node flat.Node, mut locals map[string]bool, mut names map[string]flat.NodeId) {
	if node.children_count == 0 {
		return
	}
	if node.children_count >= 3 {
		rhs_id := tc.a.child(&node, 1)
		if tc.resolve_type(rhs_id) is MultiReturn {
			tc.ownership_collect_lambda_capture_names(rhs_id, locals, mut names)
			tc.ownership_note_lambda_local_binding(tc.a.child(&node, 0), mut locals)
			for i in 2 .. node.children_count {
				tc.ownership_note_lambda_local_binding(tc.a.child(&node, i), mut locals)
			}
			return
		}
	}
	mut i := 0
	for i + 1 < node.children_count {
		lhs_id := tc.a.child(&node, i)
		rhs_id := tc.a.child(&node, i + 1)
		tc.ownership_collect_lambda_capture_names(rhs_id, locals, mut names)
		tc.ownership_note_lambda_local_binding(lhs_id, mut locals)
		i += 2
	}
}

fn (mut tc TypeChecker) ownership_collect_lambda_for_in_captures(node flat.Node, locals map[string]bool, mut names map[string]flat.NodeId) {
	if node.children_count < 3 {
		return
	}
	header := node.value.int()
	container_id := tc.a.child(&node, 2)
	tc.ownership_collect_lambda_capture_names(container_id, locals, mut names)
	mut loop_scope := locals.clone()
	tc.ownership_note_lambda_local_binding(tc.a.child(&node, 0), mut loop_scope)
	tc.ownership_note_lambda_local_binding(tc.a.child(&node, 1), mut loop_scope)
	for i in header .. node.children_count {
		tc.ownership_collect_lambda_capture_stmt(tc.a.child(&node, i), mut loop_scope, mut names)
	}
}

fn (mut tc TypeChecker) ownership_collect_lambda_for_captures(node flat.Node, locals map[string]bool, mut names map[string]flat.NodeId) {
	mut loop_scope := locals.clone()
	if node.children_count > 0 {
		init_id := tc.a.child(&node, 0)
		if tc.valid_node_id(init_id) {
			init := tc.a.nodes[int(init_id)]
			if init.kind == .decl_assign {
				tc.ownership_collect_lambda_decl_assign_captures(init, mut loop_scope, mut names)
			} else {
				tc.ownership_collect_lambda_capture_names(init_id, loop_scope, mut names)
			}
		}
	}
	if node.children_count > 1 {
		cond_id := tc.a.child(&node, 1)
		if tc.valid_node_id(cond_id) {
			tc.ownership_collect_lambda_capture_names(cond_id, loop_scope, mut names)
		}
	}
	if node.children_count > 2 {
		post_id := tc.a.child(&node, 2)
		if tc.valid_node_id(post_id) {
			tc.ownership_collect_lambda_capture_names(post_id, loop_scope, mut names)
		}
	}
	for i in 3 .. node.children_count {
		tc.ownership_collect_lambda_capture_stmt(tc.a.child(&node, i), mut loop_scope, mut names)
	}
}

fn (mut tc TypeChecker) ownership_note_lambda_local_binding(id flat.NodeId, mut locals map[string]bool) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .ident && node.value.len > 0 && node.value != '_' {
		locals[node.value] = true
	}
}

fn (mut tc TypeChecker) ownership_end_fn() {
	own_time_sw := time.new_stopwatch()
	defer {
		tc.ownership_time_ns += own_time_sw.elapsed().nanoseconds()
	}
	if tc.ownership != unsafe { nil } && tc.ownership.library_body_depth > 0 {
		mut library_st := tc.ownership_state()
		library_st.library_body_depth--
		return
	}
	if tc.ownership_checks_suppressed() {
		return
	}
	mut st := tc.ownership_state()
	if st.frames.len == 0 {
		return
	}
	if st.cur_fn.len > 0 {
		entries := tc.ownership_live_drop_entries()
		if entries.len > 0 {
			st.own_drop_records()
			existing := st.drop_at_fn_exit['${st.cur_fn}\x01${tc.ownership_drop_source_file()}'] or { []OwnershipDropEntry{} }
			merged := ownership_merge_drop_entries(existing, entries)
			st.drop_at_fn_exit['${st.cur_fn}\x01${tc.ownership_drop_source_file()}'] = merged
			tc.ownership_note_drop_types(st.cur_fn, merged)
		}
	}
	frame := st.frames.pop()
	st.cur_fn = frame.cur_fn
	st.owned_vars = frame.owned_vars.clone()
	st.owned_var_types = frame.owned_var_types.clone()
	st.moved_vars = frame.moved_vars.clone()
	st.borrowed_vars = frame.borrowed_vars.clone()
	st.array_lengths = frame.array_lengths.clone()
	st.ownership_fn_value_vars = frame.fn_value_vars.clone()
	st.pointer_index_aliases = frame.pointer_aliases.clone()
	st.scope_frames = ownership_alias_scope_frames(frame.scope_frames)
	st.path_active = frame.path_active
}

fn (mut tc TypeChecker) ownership_snapshot_frame() OwnershipFrame {
	mut st := tc.ownership_state()
	return OwnershipFrame{
		cur_fn:          st.cur_fn
		owned_vars:      st.owned_vars.clone()
		owned_var_types: st.owned_var_types.clone()
		moved_vars:      st.moved_vars.clone()
		borrowed_vars:   st.borrowed_vars.clone()
		array_lengths:   st.array_lengths.clone()
		fn_value_vars:   st.ownership_fn_value_vars.clone()
		pointer_aliases: st.pointer_index_aliases.clone()
		scope_frames:    ownership_share_scope_frames(mut st.scope_frames)
		path_active:     st.path_active
	}
}

fn (mut tc TypeChecker) ownership_restore_frame(frame OwnershipFrame) {
	mut st := tc.ownership_state()
	st.cur_fn = frame.cur_fn
	st.owned_vars = frame.owned_vars.clone()
	st.owned_var_types = frame.owned_var_types.clone()
	st.moved_vars = frame.moved_vars.clone()
	st.borrowed_vars = frame.borrowed_vars.clone()
	st.array_lengths = frame.array_lengths.clone()
	st.ownership_fn_value_vars = frame.fn_value_vars.clone()
	st.pointer_index_aliases = frame.pointer_aliases.clone()
	st.scope_frames = ownership_alias_scope_frames(frame.scope_frames)
	st.path_active = frame.path_active
}

fn (mut tc TypeChecker) ownership_begin_branch_group() {
	if tc.ownership_checks_suppressed() {
		return
	}
	tc.ownership_begin_branch_group_with_mode(false, false)
}

fn (mut tc TypeChecker) ownership_begin_value_branch_group() {
	if tc.ownership_checks_suppressed() {
		return
	}
	tc.ownership_begin_branch_group_with_mode(false, true)
}

fn (mut tc TypeChecker) ownership_begin_loop_branch_group() {
	if tc.ownership_checks_suppressed() {
		return
	}
	mut label := ''
	{
		mut st := tc.ownership_state()
		label = st.pending_loop_label
		st.pending_loop_label = ''
	}
	tc.ownership_begin_branch_group_with_label(true, false, label)
	// The body can run any number of times, so an append in it does not add a
	// known element (out[0]) but any element (out[*]).
	if tc.autofree_mode {
		tc.ownership_state().array_lengths = map[string]int{}
	}
}

fn (mut tc TypeChecker) ownership_begin_branch_group_with_mode(is_loop bool, value_context bool) {
	tc.ownership_begin_branch_group_with_label(is_loop, value_context, '')
}

fn (mut tc TypeChecker) ownership_begin_branch_group_with_label(is_loop bool, value_context bool, label string) {
	if tc.ownership_checks_suppressed() {
		return
	}
	base := tc.ownership_snapshot_frame()
	tc.ownership_state().branch_groups << OwnershipBranchGroup{
		base:          base
		branches:      []OwnershipFrame{}
		continues:     []OwnershipFrame{}
		saw_else:      false
		is_loop:       is_loop
		value_context: value_context
		label:         label
	}
}

fn (mut tc TypeChecker) ownership_add_branch_group_base() {
	if tc.ownership_checks_suppressed() {
		return
	}
	mut st := tc.ownership_state()
	if st.branch_groups.len == 0 {
		return
	}
	group_idx := st.branch_groups.len - 1
	st.branch_groups[group_idx].branches << st.branch_groups[group_idx].base
}

fn (mut tc TypeChecker) ownership_note_branch_group_else() {
	if tc.ownership_checks_suppressed() {
		return
	}
	mut st := tc.ownership_state()
	if st.branch_groups.len == 0 {
		return
	}
	group_idx := st.branch_groups.len - 1
	st.branch_groups[group_idx].saw_else = true
}

fn (mut tc TypeChecker) ownership_add_branch_group_base_if_no_else() {
	if tc.ownership_checks_suppressed() {
		return
	}
	mut st := tc.ownership_state()
	if st.branch_groups.len == 0 {
		return
	}
	group_idx := st.branch_groups.len - 1
	if st.branch_groups[group_idx].saw_else {
		return
	}
	st.branch_groups[group_idx].branches << st.branch_groups[group_idx].base
}

fn (mut tc TypeChecker) ownership_begin_branch() {
	if tc.ownership_checks_suppressed() {
		return
	}
	mut base := OwnershipFrame{}
	{
		st := tc.ownership_state()
		if st.branch_groups.len == 0 {
			return
		}
		base = st.branch_groups[st.branch_groups.len - 1].base
	}
	tc.ownership_restore_frame(base)
}

fn (mut tc TypeChecker) ownership_end_branch(branch_id flat.NodeId) {
	if tc.ownership_checks_suppressed() {
		return
	}
	snapshot := tc.ownership_snapshot_frame()
	continues := snapshot.path_active && tc.ownership_branch_continues(branch_id)
	mut base := OwnershipFrame{}
	{
		mut st := tc.ownership_state()
		if st.branch_groups.len == 0 {
			return
		}
		mut group := st.branch_groups.pop()
		if continues {
			group.branches << snapshot
		}
		base = group.base
		st.branch_groups << group
	}
	tc.ownership_restore_frame(base)
}

fn (tc &TypeChecker) ownership_expr_may_consume_array_element_method(expr_id flat.NodeId) bool {
	call_id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(call_id) {
		return false
	}
	node := tc.a.nodes[int(call_id)]
	if node.kind != .call || node.children_count == 0 {
		return false
	}
	fn_node := tc.a.child_node(&node, 0)
	return fn_node.kind == .selector && fn_node.children_count > 0
		&& fn_node.value in ['first', 'last', 'pop', 'pop_left']
}

fn (mut tc TypeChecker) ownership_after_stmt_node(id flat.NodeId) {
	if tc.ownership_checks_suppressed() || !tc.valid_node_id(id) {
		return
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.expr_stmt {
			if node.children_count > 0 {
				expr_id := tc.a.child(&node, 0)
				if tc.ownership_expr_may_consume_array_element_method(expr_id) {
					tc.ownership_consume_array_element_method_result(expr_id, 'discarded expression', id)
				}
				if tc.autofree_mode {
					tc.ownership_note_discarded_expr_drop_types(expr_id)
				}
			}
		}
		.label_stmt {
			tc.ownership_state().pending_loop_label = node.value
			return
		}
		.break_stmt {
			tc.ownership_add_loop_exit_snapshot(node.value)
			mut st := tc.ownership_state()
			st.pending_loop_label = ''
			st.path_active = false
			return
		}
		.continue_stmt {
			tc.ownership_add_loop_continue_snapshot(node.value)
			mut st := tc.ownership_state()
			st.pending_loop_label = ''
			st.path_active = false
			return
		}
		else {}
	}

	if tc.ownership != unsafe { nil } && tc.ownership.pending_loop_label.len > 0 {
		tc.ownership.pending_loop_label = ''
	}
}

fn ownership_loop_group_matches(group OwnershipBranchGroup, label string) bool {
	return group.is_loop && (label == '' || group.label == label)
}

fn (mut tc TypeChecker) ownership_add_loop_exit_snapshot(label string) {
	if tc.ownership_effects_disabled() {
		return
	}
	snapshot := tc.ownership_snapshot_frame()
	tc.ownership_add_loop_branch_frame(snapshot, label)
}

fn (mut tc TypeChecker) ownership_add_loop_continue_snapshot(label string) {
	if tc.ownership_effects_disabled() {
		return
	}
	snapshot := tc.ownership_snapshot_frame()
	mut st := tc.ownership_state()
	for i := st.branch_groups.len; i > 0; i-- {
		group_idx := i - 1
		if ownership_loop_group_matches(st.branch_groups[group_idx], label) {
			base := st.branch_groups[group_idx].base
			tc.ownership_record_loop_control_drops(base, snapshot)
			st.branch_groups[group_idx].continues << ownership_frame_without_loop_locals(base, snapshot)
			return
		}
	}
}

fn (mut tc TypeChecker) ownership_add_loop_branch_frame(frame OwnershipFrame, label string) {
	if tc.ownership_checks_suppressed() {
		return
	}
	mut st := tc.ownership_state()
	for i := st.branch_groups.len; i > 0; i-- {
		group_idx := i - 1
		if ownership_loop_group_matches(st.branch_groups[group_idx], label) {
			base := st.branch_groups[group_idx].base
			if label != '' {
				tc.ownership_record_labelled_loop_break_drops(base, frame)
			} else {
				tc.ownership_record_loop_control_drops(base, frame)
			}
			st.branch_groups[group_idx].branches << ownership_frame_without_loop_locals(base, frame)
			return
		}
	}
}

fn (mut tc TypeChecker) ownership_add_loop_continuation_frame(frame OwnershipFrame) {
	mut st := tc.ownership_state()
	for i := st.branch_groups.len; i > 0; i-- {
		group_idx := i - 1
		if st.branch_groups[group_idx].is_loop {
			st.branch_groups[group_idx].branches << frame
			return
		}
	}
}

fn (mut tc TypeChecker) ownership_record_current_loop_iteration_drops(end_body_lifetimes bool) {
	// Keep one snapshot for every syntactic loop, including an unreachable
	// iteration tail after an unconditional break or continue. C generation
	// consumes these snapshots in source order, so omitting an empty snapshot
	// shifts every later loop's destructor list.
	if tc.ownership_checks_suppressed() {
		return
	}
	snapshot := tc.ownership_snapshot_frame()
	mut base := OwnershipFrame{}
	mut found := false
	{
		st := tc.ownership_state()
		for i := st.branch_groups.len; i > 0; i-- {
			group_idx := i - 1
			if st.branch_groups[group_idx].is_loop {
				base = st.branch_groups[group_idx].base
				found = true
				break
			}
		}
	}
	if !found {
		return
	}
	if tc.comptime_for_body_depth == 0 {
		entries := tc.ownership_drop_entries_since_frame(base, snapshot)
		mut st := tc.ownership_state()
		st.own_drop_records()
		index := st.drop_loop_iteration_counts[st.cur_fn] or { 0 }
		st.drop_loop_iteration_counts[st.cur_fn] = index + 1
		st.drop_at_loop_iterations['${st.cur_fn}\x01${tc.ownership_drop_source_file()}\x01${index}'] = entries
		tc.ownership_note_drop_types(st.cur_fn, entries)
	}
	if end_body_lifetimes {
		// The body is cleaned before the post. Its exits must only drop still-live owners.
		tc.ownership_restore_frame(ownership_frame_without_loop_locals(base, snapshot))
	}
}

fn (mut tc TypeChecker) ownership_record_loop_control_drops(base OwnershipFrame, snapshot OwnershipFrame) {
	entries := tc.ownership_drop_entries_since_frame(base, snapshot)
	tc.ownership_record_loop_control_entries(entries)
}

fn (mut tc TypeChecker) ownership_record_labelled_loop_break_drops(base OwnershipFrame, snapshot OwnershipFrame) {
	mut entries := tc.ownership_drop_entries_since_frame(base, snapshot)
	entries << tc.ownership_drop_entries_for_loop_base_scope(base, snapshot)
	tc.ownership_record_loop_control_entries(entries)
}

fn (mut tc TypeChecker) ownership_record_loop_control_entries(entries []OwnershipDropEntry) {
	if tc.comptime_for_body_depth > 0 {
		return
	}
	mut st := tc.ownership_state()
	st.own_drop_records()
	index := st.drop_loop_control_counts[st.cur_fn] or { 0 }
	st.drop_loop_control_counts[st.cur_fn] = index + 1
	st.drop_at_loop_controls['${st.cur_fn}\x01${tc.ownership_drop_source_file()}\x01${index}'] = entries
	tc.ownership_note_drop_types(st.cur_fn, entries)
}

fn (mut tc TypeChecker) ownership_drop_entries_for_loop_base_scope(base OwnershipFrame, snapshot OwnershipFrame) []OwnershipDropEntry {
	if base.scope_frames.len == 0 {
		return []OwnershipDropEntry{}
	}
	scope := base.scope_frames[base.scope_frames.len - 1]
	mut entries := []OwnershipDropEntry{}
	for i := scope.decl_order.len; i > 0; i-- {
		name := scope.decl_order[i - 1]
		base_pos := base.owned_vars[name] or { continue }
		snapshot_pos := snapshot.owned_vars[name] or { continue }
		if snapshot_pos != base_pos || name in snapshot.moved_vars {
			continue
		}
		type_name := snapshot.owned_var_types.type_id(name) or { continue }
		if target := tc.ownership_owned_storage_drop_target_for_type_name(type_name) {
			entries << OwnershipDropEntry{
				map_fallback:     tc.ownership_map_fallback_index(snapshot_pos)
				name:             name
				type_name:        target.type_name
				optional_wrapper: target.optional_wrapper
				moved_paths:      tc.ownership_moved_drop_paths(name, snapshot.moved_vars)
				escaped_paths:    tc.ownership_target_escaped_paths(target, name, snapshot_pos)
			}
		}
	}
	return entries
}

fn (mut tc TypeChecker) ownership_drop_entries_since_frame(base OwnershipFrame, snapshot OwnershipFrame) []OwnershipDropEntry {
	mut candidates := []OwnershipDropCandidate{}
	for name, pos in snapshot.owned_vars {
		if ownership_frames_share_binding(base, snapshot, name) {
			continue
		}
		base_pos := base.owned_vars[name] or { flat.NodeId(-1) }
		if pos != base_pos && name !in snapshot.moved_vars && !name.contains('.')
			&& !name.contains('[') {
			candidates << OwnershipDropCandidate{
				name: name
				pos:  int(pos)
			}
		}
	}
	candidates.sort(a.pos > b.pos)
	mut entries := []OwnershipDropEntry{}
	for candidate in candidates {
		type_name := snapshot.owned_var_types.type_id(candidate.name) or { continue }
		// Only a local declared in the body gets aggregate cleanup; see ownership_live_drop_entry_in_scope.
		declared_local := ownership_frame_declares_name(snapshot, candidate.name)
		if target := tc.ownership_owned_storage_drop_target(type_name, declared_local) {
			entries << OwnershipDropEntry{
				map_fallback:     tc.ownership_map_fallback_index(flat.NodeId(candidate.pos))
				name:             candidate.name
				type_name:        target.type_name
				optional_wrapper: target.optional_wrapper
				moved_paths:      tc.ownership_moved_drop_paths(candidate.name, snapshot.moved_vars)
				escaped_paths:    tc.ownership_target_escaped_paths(target, candidate.name, flat.NodeId(candidate.pos))
			}
		}
	}
	// A local of the body that a struct update moved still owns the fields that
	// the update replaced, as at the end of a scope.
	if tc.autofree_mode && tc.ownership_state().moved_assoc_base_owners.len > 0 {
		for name, move in snapshot.moved_vars {
			if ownership_frame_declares_name(snapshot, name)
				&& !ownership_frames_share_binding(base, snapshot, name) {
				tc.ownership_delayed_assoc_drops(name, move, mut entries)
			}
		}
	}
	return entries
}

fn ownership_frame_without_loop_locals(base OwnershipFrame, snapshot OwnershipFrame) OwnershipFrame {
	mut local_names := []string{}
	for name, pos in snapshot.owned_vars {
		base_pos := base.owned_vars[name] or { flat.NodeId(-1) }
		if pos != base_pos && !ownership_frames_share_binding(base, snapshot, name) {
			local_names << name
		}
	}
	for name in snapshot.moved_vars.keys() {
		if name !in base.owned_vars && name !in local_names
			&& !ownership_frames_share_binding(base, snapshot, name) {
			local_names << name
		}
	}
	mut owned_vars := snapshot.owned_vars.clone()
	mut owned_var_types := snapshot.owned_var_types.clone()
	mut moved_vars := snapshot.moved_vars.clone()
	borrowed_vars := ownership_loop_borrows_without_locals(base, snapshot)
	mut array_lengths := snapshot.array_lengths.clone()
	mut fn_value_vars := snapshot.fn_value_vars.clone()
	mut pointer_aliases := snapshot.pointer_aliases.clone()
	for name in local_names {
		owned_vars.delete(name)
		owned_var_types.delete(name)
		moved_vars.delete(name)
		array_lengths.delete(name)
		fn_value_vars.delete(name)
		pointer_aliases.delete(name)
	}
	for name in pointer_aliases.keys() {
		if name !in base.pointer_aliases && !ownership_frame_declares_name(base, name) {
			pointer_aliases.delete(name)
		}
	}
	return OwnershipFrame{
		cur_fn:          snapshot.cur_fn
		owned_vars:      owned_vars
		owned_var_types: owned_var_types
		moved_vars:      moved_vars
		borrowed_vars:   borrowed_vars
		array_lengths:   array_lengths
		fn_value_vars:   fn_value_vars
		pointer_aliases: pointer_aliases
		scope_frames:    ownership_alias_scope_frames(base.scope_frames)
		path_active:     snapshot.path_active
	}
}

// A transferred local can cease owning storage before its declaration ends.
// End its loan by lexical identity, restoring any alias it shadowed as pop_scope does.
fn ownership_loop_borrows_without_locals(base OwnershipFrame, snapshot OwnershipFrame) map[string][]BorrowInfo {
	mut borrowed_vars := snapshot.borrowed_vars.clone()
	for i := snapshot.scope_frames.len - 1; i >= 0; i-- {
		scope := snapshot.scope_frames[i]
		if scope.cur_fn != snapshot.cur_fn { continue }
		for j := scope.decl_order.len - 1; j >= 0; j-- {
			name := scope.decl_order[j]
			if i < base.scope_frames.len && scope.cur_fn == base.scope_frames[i].cur_fn
				&& scope.scope_id == base.scope_frames[i].scope_id
				&& name in base.scope_frames[i].names {
				continue
			}
			for source in borrowed_vars.keys() {
				borrows := borrowed_vars[source] or { continue }
				mut remaining := []BorrowInfo{}
				for borrow in borrows {
					if borrow.borrower != name
						&& !ownership_storage_key_is_descendant(borrow.borrower, name) {
						remaining << borrow
					}
				}
				if remaining.len == 0 {
					borrowed_vars.delete(source)
				} else {
					borrowed_vars[source] = remaining
				}
			}
			saved := scope.names[name] or { continue }
			for previous in saved.borrows {
				mut borrows := (borrowed_vars[previous.var_name] or { []BorrowInfo{} }).clone()
				if previous.borrow !in borrows {
					borrows << previous.borrow
					borrowed_vars[previous.var_name] = borrows
				}
			}
		}
	}
	return borrowed_vars
}

// Ownership may change at an assignment while the binding keeps its outer
// lifetime. An inner declaration with the same spelling has another frame.
fn ownership_frames_share_binding(base OwnershipFrame, snapshot OwnershipFrame, name string) bool {
	root := name.all_before('.').all_before('[')
	mut base_index := -1
	for i := base.scope_frames.len - 1; i >= 0; i-- {
		scope := base.scope_frames[i]
		if scope.cur_fn == base.cur_fn && root in scope.names {
			base_index = i
			break
		}
	}
	if base_index < 0 { return false }
	for i := snapshot.scope_frames.len - 1; i >= 0; i-- {
		scope := snapshot.scope_frames[i]
		if scope.cur_fn == snapshot.cur_fn && root in scope.names {
			return i == base_index && scope.cur_fn == base.scope_frames[base_index].cur_fn
				&& scope.scope_id == base.scope_frames[base_index].scope_id
		}
	}
	return false
}

fn ownership_frame_declares_name(frame OwnershipFrame, name string) bool {
	for scope in frame.scope_frames {
		if name in scope.decl_order {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) ownership_take_loop_continue_snapshots() []OwnershipFrame {
	if tc.ownership_checks_suppressed() {
		return []OwnershipFrame{}
	}
	mut st := tc.ownership_state()
	for i := st.branch_groups.len; i > 0; i-- {
		group_idx := i - 1
		if st.branch_groups[group_idx].is_loop {
			frames := st.branch_groups[group_idx].continues.clone()
			st.branch_groups[group_idx].continues = []OwnershipFrame{}
			return frames
		}
	}
	return []OwnershipFrame{}
}

fn (mut tc TypeChecker) ownership_merge_loop_continue_snapshots() {
	if tc.ownership_checks_suppressed() {
		return
	}
	frames := tc.ownership_take_loop_continue_snapshots()
	for frame in frames {
		tc.ownership_add_loop_continuation_frame(frame)
	}
}

fn (mut tc TypeChecker) ownership_apply_loop_continue_snapshots(post_id flat.NodeId) {
	if tc.ownership_checks_suppressed() {
		return
	}
	frames := tc.ownership_take_loop_continue_snapshots()
	if frames.len == 0 {
		return
	}
	saved := tc.ownership_snapshot_frame()
	for frame in frames {
		tc.ownership_restore_frame(frame)
		if tc.valid_node_id(post_id) {
			tc.check_node(post_id)
		}
		tc.ownership_add_loop_continuation_frame(tc.ownership_snapshot_frame())
	}
	tc.ownership_restore_frame(saved)
}

fn (mut tc TypeChecker) ownership_end_loop_branch(node flat.Node, body_start int) {
	if tc.ownership_checks_suppressed() {
		return
	}
	snapshot := tc.ownership_snapshot_frame()
	continues := snapshot.path_active
		&& !tc.ownership_statement_sequence_definitely_returns(node, body_start)
	mut base := OwnershipFrame{}
	{
		mut st := tc.ownership_state()
		if st.branch_groups.len == 0 {
			return
		}
		mut group := st.branch_groups.pop()
		if continues {
			group.branches << ownership_frame_without_loop_locals(group.base, snapshot)
		}
		base = group.base
		st.branch_groups << group
	}
	tc.ownership_restore_frame(base)
}

fn (tc &TypeChecker) ownership_statement_sequence_definitely_returns(node flat.Node, body_start int) bool {
	start := if body_start < 0 { 0 } else { body_start }
	if start >= node.children_count {
		return false
	}
	for i in start .. node.children_count {
		if tc.stmt_definitely_returns(tc.a.child(&node, i)) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) ownership_statement_sequence_may_break(node flat.Node, body_start int) bool {
	start := if body_start < 0 { 0 } else { body_start }
	if start >= node.children_count {
		return false
	}
	for i in start .. node.children_count {
		stmt_id := tc.a.child(&node, i)
		if tc.ownership_stmt_may_break(stmt_id) {
			return true
		}
		if tc.ownership_stmt_definitely_exits_before_loop_post(stmt_id) {
			return false
		}
	}
	return false
}

fn (tc &TypeChecker) ownership_statement_sequence_can_reach_loop_post(node flat.Node, body_start int) bool {
	start := if body_start < 0 { 0 } else { body_start }
	if start >= node.children_count {
		return true
	}
	for i in start .. node.children_count {
		if tc.ownership_stmt_definitely_exits_before_loop_post(tc.a.child(&node, i)) {
			return false
		}
	}
	return true
}

fn (tc &TypeChecker) ownership_statement_sequence_can_continue(node flat.Node, body_start int) bool {
	start := if body_start < 0 { 0 } else { body_start }
	if start >= node.children_count {
		return true
	}
	for i in start .. node.children_count {
		if tc.ownership_stmt_definitely_exits_statement_sequence(tc.a.child(&node, i)) {
			return false
		}
	}
	return true
}

fn (tc &TypeChecker) ownership_statement_sequence_definitely_breaks(node flat.Node, body_start int) bool {
	start := if body_start < 0 { 0 } else { body_start }
	if start >= node.children_count {
		return false
	}
	for i in start .. node.children_count {
		stmt_id := tc.a.child(&node, i)
		if tc.ownership_stmt_definitely_breaks_statement_sequence(stmt_id) {
			return true
		}
		if tc.ownership_stmt_definitely_exits_statement_sequence(stmt_id) {
			return false
		}
	}
	return false
}

fn (tc &TypeChecker) ownership_stmt_definitely_exits_statement_sequence(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.break_stmt, .continue_stmt, .return_stmt {
			return true
		}
		.for_stmt, .for_in_stmt, .fn_literal, .lambda_expr {
			return false
		}
		.block {
			return !tc.ownership_statement_sequence_can_continue(node, 0)
		}
		.if_expr {
			if node.children_count < 3 {
				return false
			}
			return tc.ownership_stmt_definitely_exits_statement_sequence(tc.a.child(&node, 1))
				&& tc.ownership_stmt_definitely_exits_statement_sequence(tc.a.child(&node, 2))
		}
		.match_stmt {
			if node.children_count < 2 {
				return false
			}
			mut has_else := false
			for i in 1 .. node.children_count {
				branch_id := tc.a.child(&node, i)
				if !tc.valid_node_id(branch_id) {
					return false
				}
				branch := tc.a.nodes[int(branch_id)]
				if branch.kind != .match_branch {
					return false
				}
				if branch.value == 'else' {
					has_else = true
				}
				if !tc.ownership_match_branch_definitely_exits_statement_sequence(branch) {
					return false
				}
			}
			return has_else || tc.match_covers_all_variants(node)
		}
		else {}
	}

	return false
}

fn (tc &TypeChecker) ownership_stmt_definitely_breaks_statement_sequence(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.break_stmt, .continue_stmt {
			return true
		}
		.return_stmt, .for_stmt, .for_in_stmt, .fn_literal, .lambda_expr {
			return false
		}
		.block {
			return tc.ownership_statement_sequence_definitely_breaks(node, 0)
		}
		.if_expr {
			if node.children_count < 3 {
				return false
			}
			return tc.ownership_stmt_definitely_breaks_statement_sequence(tc.a.child(&node, 1))
				&& tc.ownership_stmt_definitely_breaks_statement_sequence(tc.a.child(&node, 2))
		}
		.match_stmt {
			if node.children_count < 2 {
				return false
			}
			mut has_else := false
			for i in 1 .. node.children_count {
				branch_id := tc.a.child(&node, i)
				if !tc.valid_node_id(branch_id) {
					return false
				}
				branch := tc.a.nodes[int(branch_id)]
				if branch.kind != .match_branch {
					return false
				}
				if branch.value == 'else' {
					has_else = true
				}
				if !tc.ownership_match_branch_definitely_breaks_statement_sequence(branch) {
					return false
				}
			}
			return has_else || tc.match_covers_all_variants(node)
		}
		else {}
	}

	return false
}

fn (tc &TypeChecker) ownership_stmt_may_break(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.break_stmt {
			return true
		}
		.for_stmt, .for_in_stmt, .fn_literal, .lambda_expr {
			return false
		}
		.block {
			return tc.ownership_statement_sequence_may_break(node, 0)
		}
		.if_expr {
			for i in 1 .. node.children_count {
				if tc.ownership_stmt_may_break(tc.a.child(&node, i)) {
					return true
				}
			}
			return false
		}
		.match_stmt {
			for i in 1 .. node.children_count {
				branch_id := tc.a.child(&node, i)
				if !tc.valid_node_id(branch_id) {
					continue
				}
				branch := tc.a.nodes[int(branch_id)]
				if branch.kind == .match_branch && tc.ownership_match_branch_may_break(branch) {
					return true
				}
			}
			return false
		}
		else {}
	}

	for i in 0 .. node.children_count {
		if tc.ownership_stmt_may_break(tc.a.child(&node, i)) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) ownership_stmt_definitely_exits_before_loop_post(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.break_stmt, .return_stmt {
			return true
		}
		.continue_stmt {
			return false
		}
		.for_stmt, .for_in_stmt, .fn_literal, .lambda_expr {
			return false
		}
		.block {
			return !tc.ownership_statement_sequence_can_reach_loop_post(node, 0)
		}
		.if_expr {
			if node.children_count < 3 {
				return false
			}
			return tc.ownership_stmt_definitely_exits_before_loop_post(tc.a.child(&node, 1))
				&& tc.ownership_stmt_definitely_exits_before_loop_post(tc.a.child(&node, 2))
		}
		.match_stmt {
			if node.children_count < 2 {
				return false
			}
			mut has_else := false
			for i in 1 .. node.children_count {
				branch_id := tc.a.child(&node, i)
				if !tc.valid_node_id(branch_id) {
					return false
				}
				branch := tc.a.nodes[int(branch_id)]
				if branch.kind != .match_branch {
					return false
				}
				if branch.value == 'else' {
					has_else = true
				}
				if !tc.ownership_match_branch_definitely_exits_before_loop_post(branch) {
					return false
				}
			}
			return has_else || tc.match_covers_all_variants(node)
		}
		else {}
	}

	return false
}

fn (tc &TypeChecker) ownership_match_branch_may_break(branch flat.Node) bool {
	body_start := if branch.value == 'else' { 0 } else { branch.value.int() }
	return tc.ownership_statement_sequence_may_break(branch, body_start)
}

fn (tc &TypeChecker) ownership_match_branch_definitely_exits_before_loop_post(branch flat.Node) bool {
	body_start := if branch.value == 'else' { 0 } else { branch.value.int() }
	return !tc.ownership_statement_sequence_can_reach_loop_post(branch, body_start)
}

fn (tc &TypeChecker) ownership_match_branch_definitely_exits_statement_sequence(branch flat.Node) bool {
	body_start := if branch.value == 'else' { 0 } else { branch.value.int() }
	return !tc.ownership_statement_sequence_can_continue(branch, body_start)
}

fn (tc &TypeChecker) ownership_match_branch_definitely_breaks_statement_sequence(branch flat.Node) bool {
	body_start := if branch.value == 'else' { 0 } else { branch.value.int() }
	return tc.ownership_statement_sequence_definitely_breaks(branch, body_start)
}

fn (mut tc TypeChecker) ownership_bind_for_in_vars(key_id flat.NodeId, val_id flat.NodeId, container_id flat.NodeId, has_val bool) {
	if tc.ownership_effects_disabled() {
		return
	}
	container_name := tc.ownership_expr_ident_name(container_id)
	clean0 := unwrap_pointer(tc.resolve_type(container_id))
	clean := if clean0 is Alias { unwrap_pointer(clean0.base_type) } else { clean0 }
	// The transformer prepends independent clone assignments for array, fixed-array and map
	// bindings before the user loop body runs. C generation clones string map keys directly.
	clones_storage_binding := clean is Array || clean is ArrayFixed || clean is Map
	if clean is Map && has_val {
		key_name := tc.ownership_lhs_name(key_id)
		tc.ownership_bind_for_in_var_from_storage(key_name, '', key_id, true)
	}
	target_id := if has_val { val_id } else { key_id }
	target_name := tc.ownership_lhs_name(target_id)
	// Map bindings always clone (or stay views), so the map source only names the
	// container a non-clonable value binding borrows from.
	source_name := if container_name.len > 0 {
		'${container_name}[*]'
	} else {
		''
	}
	tc.ownership_bind_for_in_var_from_storage(target_name, source_name, target_id, clones_storage_binding)
}

// ownership_for_in_mut_value_type returns the element type stored by a `for mut`
// loop binding, whose scope type is a pointer to the element when V represents the
// mutable binding that way in generated code.
fn (tc &TypeChecker) ownership_for_in_mut_value_type(container_id flat.NodeId, target_id flat.NodeId) Type {
	binding_type := tc.resolve_type(target_id)
	if binding_type is Pointer {
		container_type := tc.for_in_iterable_type(container_id)
		elem_type := match container_type {
			Array { *container_type.elem_type }
			ArrayFixed { *container_type.elem_type }
			Map { *container_type.value_type }
			else { binding_type }
		}
		clean_elem := unalias_type(elem_type)
		if clean_elem !is Pointer && clean_elem !is OptionType {
			return elem_type
		}
	}
	return binding_type
}

fn (mut tc TypeChecker) ownership_bind_mut_for_in_var(key_id flat.NodeId, val_id flat.NodeId, container_id flat.NodeId, has_val bool) {
	if tc.ownership_effects_disabled() {
		return
	}
	clean0 := unwrap_pointer(tc.resolve_type(container_id))
	clean := if clean0 is Alias { unwrap_pointer(clean0.base_type) } else { clean0 }
	// C generation clones string map keys even when the value is borrowed mutably.
	if clean is Map && has_val && clean.key_type is String {
		key_name := tc.ownership_lhs_name(key_id)
		tc.ownership_bind_for_in_var_from_storage(key_name, '', key_id, true)
	}
	target_id := if has_val { val_id } else { key_id }
	target_name := tc.ownership_lhs_name(target_id)
	target_type := tc.ownership_for_in_mut_value_type(container_id, target_id)
	if target_name.len == 0 || target_name == '_'
		|| !tc.ownership_type_requires_destruction(target_type) {
		return
	}
	tc.ownership_note_decl(target_name)
	tc.ownership_release_borrower(target_name)
	tc.ownership_clear_descendant_state(target_name)
	{
		mut st := tc.ownership_state()
		st.owned_vars.delete(target_name)
		st.owned_var_types.delete(target_name)
		st.moved_vars.delete(target_name)
		st.ownership_fn_value_vars.delete(target_name)
	}
	container_name := tc.ownership_expr_ident_name(container_id)
	source_name := if container_name.len > 0 {
		'${container_name}[*]'
	} else {
		'${tc.ownership_state().cur_fn}__for_in_source_${int(container_id)}[*]'
	}
	tc.ownership_add_borrow(source_name, target_name, target_id, true)
}

// ownership_projection_value_type returns the type of the value read by `id`. A `for mut`
// binding resolves to a pointer to its container slot, but reading it copies the element.
fn (tc &TypeChecker) ownership_projection_value_type(id flat.NodeId) Type {
	typ := tc.resolve_type(id)
	if typ !is Pointer {
		return typ
	}
	clean_id := tc.ownership_unwrap_expr(id)
	if tc.valid_node_id(clean_id) {
		node := tc.a.nodes[int(clean_id)]
		if node.kind == .ident && tc.ownership_name_is_mut_loop_binding(node.value) {
			return unwrap_pointer(typ)
		}
	}
	return typ
}

// ownership_expr_reads_mut_loop_binding reports whether `id` reads a live `for mut` loop
// binding or a field or element projected from it.
fn (tc &TypeChecker) ownership_expr_reads_mut_loop_binding(id flat.NodeId) bool {
	mut cur := id
	for tc.valid_node_id(cur) {
		node := tc.a.nodes[int(cur)]
		if node.kind in [.paren, .cast_expr, .expr_stmt, .selector, .index]
			&& node.children_count > 0 {
			cur = tc.a.child(&node, 0)
			continue
		}
		return node.kind == .ident && tc.ownership_name_is_mut_loop_binding(node.value)
	}
	return false
}

// ownership_name_is_mut_loop_binding reports whether `name` is a live `for mut` loop
// binding, recorded by ownership_bind_mut_for_in_var as a mutable borrow of its container
// slot. Like a `mut` parameter, such a binding is a view of storage it does not own, so a
// by-value read of it or of its fields is an independent copy rather than a move or alias.
fn (tc &TypeChecker) ownership_name_is_mut_loop_binding(name string) bool {
	if name == '' || tc.ownership == unsafe { nil } || tc.ownership.borrowed_vars.len == 0 {
		return false
	}
	for _, borrows in tc.ownership.borrowed_vars {
		for borrow in borrows {
			if borrow.is_mut && borrow.borrower == name && tc.valid_node_id(borrow.pos)
				&& tc.a.node(tc.direct_parent_id(borrow.pos)).kind == .for_in_stmt {
				return true
			}
		}
	}
	return false
}

// ownership_name_is_mut_guard_view_binding reports whether `name` is a `mut` optional
// guard binding (`if mut v := p.field`) recorded as a mutable borrow of the storage it
// aliases. The binding shares that storage's heap box, so it cannot be copied out.
fn (tc &TypeChecker) ownership_name_is_mut_guard_view_binding(name string) bool {
	if name == '' || tc.ownership == unsafe { nil } || tc.ownership.borrowed_vars.len == 0 {
		return false
	}
	for _, borrows in tc.ownership.borrowed_vars {
		for borrow in borrows {
			if !borrow.is_mut || borrow.borrower != name || !tc.valid_node_id(borrow.pos) {
				continue
			}
			guard := tc.a.node(borrow.pos)
			if guard.kind != .decl_assign || guard.children_count < 2 {
				continue
			}
			// A local inherits the guard's loan when it copies a smartcast of the binding
			// (see ownership_inherit_smartcast_view), so it views the same storage.
			lhs := tc.a.child_node(guard, 0)
			if lhs.kind == .ident && lhs.is_mut {
				return true
			}
		}
	}
	return false
}

// ownership_name_is_loop_view_binding reports whether `name` is a `for` value binding
// that views its container slot without a clone, recorded as an immutable borrow.
fn (tc &TypeChecker) ownership_name_is_loop_view_binding(name string) bool {
	if name == '' || tc.ownership == unsafe { nil } || tc.ownership.borrowed_vars.len == 0 {
		return false
	}
	for _, borrows in tc.ownership.borrowed_vars {
		for borrow in borrows {
			if !borrow.is_mut && borrow.borrower == name && tc.valid_node_id(borrow.pos)
				&& tc.a.node(tc.direct_parent_id(borrow.pos)).kind == .for_in_stmt {
				return true
			}
		}
	}
	return false
}

fn (mut tc TypeChecker) ownership_bind_array_dsl_element(node flat.Node, target_name string, elem_type Type) {
	if tc.ownership_effects_disabled() || target_name == ''
		|| !tc.ownership_type_requires_destruction(elem_type) || node.children_count == 0 {
		return
	}
	fn_node := tc.a.child_node(&node, 0)
	if fn_node.kind != .selector || fn_node.children_count == 0 {
		return
	}
	receiver_id := tc.a.child(fn_node, 0)
	receiver_name := tc.ownership_expr_ident_name(receiver_id)
	source_name := if receiver_name.len > 0 {
		'${receiver_name}[*]'
	} else {
		'${tc.ownership_state().cur_fn}__array_dsl_source_${int(receiver_id)}[*]'
	}
	tc.ownership_note_decl(target_name)
	tc.ownership_release_borrower(target_name)
	tc.ownership_clear_descendant_state(target_name)
	{
		mut st := tc.ownership_state()
		st.owned_vars.delete(target_name)
		st.owned_var_types.delete(target_name)
		st.moved_vars.delete(target_name)
		st.ownership_fn_value_vars.delete(target_name)
	}
	tc.ownership_add_borrow(source_name, target_name, receiver_id, false)
}

fn (mut tc TypeChecker) check_array_dsl_fn_borrows_element(node flat.Node, elem_type Type, pos flat.NodeId, label string) {
	if !tc.ownership_type_requires_destruction(elem_type) || node.children_count < 2 {
		return
	}
	mapper_id := tc.call_arg_value(tc.a.child(&node, 1))
	mapper_type := tc.resolve_type(mapper_id)
	mapper := fn_type_from_type(mapper_type) or { return }
	if mapper.params.len == 0 || unalias_type(fn_param_type(mapper, 0)) is Pointer {
		return
	}
	tc.record_error(.call_arg_mismatch, '${label} cannot consume borrowed `${elem_type.name()}` elements; use a pointer parameter or clone the element', pos)
}

fn (mut tc TypeChecker) ownership_bind_for_in_var_from_storage(target_name string, source_name string, target_id flat.NodeId, clones_storage_binding bool) bool {
	if target_name == '' || target_name == '_' {
		return false
	}
	tc.ownership_note_decl(target_name)
	tc.ownership_release_borrower(target_name)
	mut moved_types := []u32{}
	mut view_source := ''
	if clones_storage_binding {
		target_type := tc.resolve_type(target_id)
		if tc.ownership_type_requires_destruction(target_type) {
			if _ := tc.ownership_default_clone_missing_method(target_type) {
				// No clone is emitted for this binding, so it stays a non-owning
				// view: dropping the shallow copy would destroy container storage.
				// Record it as a borrow of the container, so moving the binding into
				// another owner is rejected instead of dropping the same box twice.
				view_source = source_name
			} else {
				moved_types << target_type.source_type_id()
			}
		}
	} else if source_name != '' {
		moved_types = tc.ownership_move_overlapping_dynamic_storage(source_name, target_name, target_id, false, '', true)
	}
	tc.ownership_clear_descendant_state(target_name)
	{
		mut st := tc.ownership_state()
		st.owned_vars.delete(target_name)
		st.owned_var_types.delete(target_name)
		st.moved_vars.delete(target_name)
		st.ownership_fn_value_vars.delete(target_name)
	}
	if view_source != '' {
		tc.ownership_add_borrow(view_source, target_name, target_id, false)
	}
	if moved_types.len == 0 {
		return false
	}
	tc.ownership_mark_owned_name(target_name, moved_types[0], target_id)
	return true
}

fn (tc &TypeChecker) ownership_branch_continues(branch_id flat.NodeId) bool {
	if !tc.valid_node_id(branch_id) {
		return true
	}
	node := tc.a.nodes[int(branch_id)]
	if node.kind == .match_branch {
		return !tc.ownership_match_branch_definitely_exits_statement_sequence(node)
	}
	if node.kind == .select_branch {
		return !tc.ownership_select_branch_definitely_exits_statement_sequence(node)
	}
	return !tc.ownership_stmt_definitely_exits_statement_sequence(branch_id)
}

fn (tc &TypeChecker) ownership_branch_breaks_loop(branch_id flat.NodeId) bool {
	if !tc.valid_node_id(branch_id) {
		return false
	}
	node := tc.a.nodes[int(branch_id)]
	if node.kind == .match_branch {
		return tc.ownership_match_branch_definitely_breaks_statement_sequence(node)
	}
	if node.kind == .select_branch {
		return tc.ownership_select_branch_definitely_breaks_statement_sequence(node)
	}
	return tc.ownership_stmt_definitely_breaks_statement_sequence(branch_id)
}

fn (tc &TypeChecker) ownership_select_branch_body_start(branch flat.Node) int {
	return if branch.value == 'recv' && branch.children_count >= 2 { 2 } else { 0 }
}

fn (tc &TypeChecker) ownership_select_branch_definitely_exits_statement_sequence(branch flat.Node) bool {
	return !tc.ownership_statement_sequence_can_continue(branch, tc.ownership_select_branch_body_start(branch))
}

fn (tc &TypeChecker) ownership_select_branch_definitely_breaks_statement_sequence(branch flat.Node) bool {
	return tc.ownership_statement_sequence_definitely_breaks(branch, tc.ownership_select_branch_body_start(branch))
}

fn (mut tc TypeChecker) ownership_end_branch_group() {
	if tc.ownership_checks_suppressed() {
		return
	}
	mut group := OwnershipBranchGroup{}
	{
		mut st := tc.ownership_state()
		if st.branch_groups.len == 0 {
			return
		}
		group = st.branch_groups.pop()
	}
	tc.ownership_restore_frame(group.base)
	tc.ownership_merge_branch_array_lengths(group)
	tc.ownership_merge_branch_fn_value_vars(group)
	tc.ownership_merge_branch_pointer_aliases(group)
	tc.ownership_merge_branch_owned(group)
	tc.ownership_merge_branch_scope_frames(group)
	if group.branches.len == 0 {
		tc.ownership_state().path_active = false
	}
	if group.value_context {
		tc.ownership_state().pending_value_branch_groups << group
		return
	}
	tc.ownership_merge_branch_moved(group)
	tc.ownership_merge_branch_borrows(group)
	if group.is_loop {
		merged := tc.ownership_snapshot_frame()
		tc.ownership_restore_frame(ownership_frame_without_loop_locals(group.base, merged))
	}
}

// ownership_drop_pending_branch_moves forgets the moves of `name` that value branches
// (`if`, `match` and `or` expressions) inherited from before the branches, when `name` gets
// a new value. Pending moves are merged after the assignment, and would mark the new value as
// moved: `s` in `arr << s; s = f() or { d }` would stay a moved name, so the next `arr << s`
// would not record its move, and the assignment after it would free the element of `arr`.
// A move inside a branch, as in `s = if c { eat(s) } else { d }`, is kept: the assignment
// drops the old value on every path, so later uses of `s` must stay rejected.
fn (mut tc TypeChecker) ownership_drop_pending_branch_moves(name string) {
	mut st := tc.ownership_state()
	for mut group in st.pending_value_branch_groups {
		if name !in group.base.moved_vars {
			continue
		}
		for mut branch in group.branches {
			branch.moved_vars.delete(name)
		}
	}
}

fn (mut tc TypeChecker) ownership_merge_branch_scope_frames(group OwnershipBranchGroup) {
	if group.branches.len == 0 {
		return
	}
	mut st := tc.ownership_state()
	for branch in group.branches {
		for idx, branch_scope in branch.scope_frames {
			if idx >= st.scope_frames.len || idx >= group.base.scope_frames.len {
				continue
			}
			if st.scope_frames[idx].cur_fn != branch_scope.cur_fn
				|| group.base.scope_frames[idx].cur_fn != branch_scope.cur_fn {
				continue
			}
			base_defers := group.base.scope_frames[idx].defer_stmts
			for defer_id in branch_scope.defer_stmts {
				if defer_id in base_defers || defer_id in st.scope_frames[idx].defer_stmts {
					continue
				}
				st.scope_frames[idx].defer_stmts << defer_id
			}
		}
	}
}

fn (mut tc TypeChecker) ownership_merge_branch_moved(group OwnershipBranchGroup) {
	mut st := tc.ownership_state()
	for branch in group.branches {
		for name, info in branch.moved_vars {
			if name in group.base.owned_vars || name in group.base.moved_vars
				|| name in branch.owned_vars {
				st.moved_vars[name] = info
			}
		}
	}
	if group.branches.len == 0 {
		return
	}
	mut definitely_moved := []string{}
	for name, _ in group.base.owned_vars {
		mut moved_on_every_path := true
		for branch in group.branches {
			// Different overlapping descendants can remain owned on different paths.
			if name !in branch.moved_vars {
				moved_on_every_path = false
				break
			}
		}
		if moved_on_every_path {
			definitely_moved << name
		}
	}
	for name in definitely_moved {
		st.owned_vars.delete(name)
		st.owned_var_types.delete(name)
		for owned_name in st.owned_vars.keys() {
			if ownership_storage_keys_overlap(name, owned_name) {
				st.owned_vars.delete(owned_name)
				st.owned_var_types.delete(owned_name)
			}
		}
	}
}

fn (mut tc TypeChecker) ownership_merge_branch_borrows(group OwnershipBranchGroup) {
	mut st := tc.ownership_state()
	for branch in group.branches {
		for name, borrows in branch.borrowed_vars {
			if name !in group.base.owned_vars && name !in group.base.borrowed_vars && !tc.ownership_storage_participates(name) {
				continue
			}
			mut merged := st.borrowed_vars[name] or { []BorrowInfo{} }
			for borrow in borrows {
				mut exists := false
				for existing in merged {
					if existing.borrower == borrow.borrower && existing.pos == borrow.pos
						&& existing.is_mut == borrow.is_mut {
						exists = true
						break
					}
				}
				if !exists {
					merged << borrow
				}
			}
			if merged.len > 0 {
				st.borrowed_vars[name] = merged
			}
		}
	}
}

fn (mut tc TypeChecker) ownership_flush_value_branch_moves() {
	mut groups := []OwnershipBranchGroup{}
	{
		mut st := tc.ownership_state()
		if st.pending_value_branch_groups.len == 0 {
			return
		}
		groups = st.pending_value_branch_groups.clone()
		st.pending_value_branch_groups = []OwnershipBranchGroup{}
	}
	if tc.ownership_effects_disabled() {
		return
	}
	for group in groups {
		tc.ownership_merge_branch_moved(group)
		tc.ownership_merge_branch_borrows(group)
	}
}

fn (mut tc TypeChecker) ownership_merge_branch_array_lengths(group OwnershipBranchGroup) {
	if group.branches.len == 0 {
		return
	}
	mut names := map[string]bool{}
	for name, _ in group.base.array_lengths {
		names[name] = true
	}
	for branch in group.branches {
		for name, _ in branch.array_lengths {
			names[name] = true
		}
	}
	mut st := tc.ownership_state()
	for name, _ in names {
		mut has_candidate := false
		mut candidate := 0
		mut all_same := true
		for branch in group.branches {
			length := branch.array_lengths[name] or {
				all_same = false
				break
			}
			if !has_candidate {
				candidate = length
				has_candidate = true
				continue
			}
			if length != candidate {
				all_same = false
				break
			}
		}
		if all_same && has_candidate {
			st.array_lengths[name] = candidate
		} else {
			st.array_lengths.delete(name)
		}
	}
}

fn (mut tc TypeChecker) ownership_merge_branch_fn_value_vars(group OwnershipBranchGroup) {
	if group.branches.len == 0 {
		return
	}
	mut names := map[string]bool{}
	for name, _ in group.base.fn_value_vars {
		names[name] = true
	}
	for branch in group.branches {
		for name, _ in branch.fn_value_vars {
			names[name] = true
		}
	}
	mut st := tc.ownership_state()
	for name, _ in names {
		mut has_candidate := false
		mut candidate := ''
		mut all_same := true
		for branch in group.branches {
			fn_name := branch.fn_value_vars[name] or {
				all_same = false
				break
			}
			if !has_candidate {
				candidate = fn_name
				has_candidate = true
				continue
			}
			if fn_name != candidate {
				all_same = false
				break
			}
		}
		if all_same && has_candidate {
			st.ownership_fn_value_vars[name] = candidate
		} else {
			st.ownership_fn_value_vars.delete(name)
		}
	}
}

// ownership_merge_branch_pointer_aliases preserves exact aliases only when every continuing
// branch agrees. If an alias exists on just some paths, or can name different indexed storage,
// retain an unknown marker so later assignments clone conservatively.
fn (mut tc TypeChecker) ownership_merge_branch_pointer_aliases(group OwnershipBranchGroup) {
	if group.branches.len == 0 {
		return
	}
	mut names := map[string]bool{}
	for name, _ in group.base.pointer_aliases {
		names[name] = true
	}
	for branch in group.branches {
		for name, _ in branch.pointer_aliases {
			names[name] = true
		}
	}
	mut st := tc.ownership_state()
	for name, _ in names {
		mut candidate := ''
		mut saw_alias := false
		mut all_same := true
		for branch in group.branches {
			source := branch.pointer_aliases[name] or {
				all_same = false
				continue
			}
			if !saw_alias {
				candidate = source
				saw_alias = true
			} else if source != candidate {
				all_same = false
			}
		}
		if !saw_alias {
			st.pointer_index_aliases.delete(name)
		} else if all_same {
			st.pointer_index_aliases[name] = candidate
		} else {
			st.pointer_index_aliases[name] = ownership_unknown_pointer_index_alias
		}
	}
}

fn (mut tc TypeChecker) ownership_merge_branch_owned(group OwnershipBranchGroup) {
	tc.ownership_clear_branch_overwritten_owned(group)
	for branch in group.branches {
		for name, pos in branch.owned_vars {
			if name in branch.moved_vars {
				continue
			}
			type_name := branch.owned_var_types.type_id(name) or { flat.source_type_string }
			tc.ownership_mark_owned_name(name, type_name, pos)
		}
	}
}

fn (mut tc TypeChecker) ownership_clear_branch_overwritten_owned(group OwnershipBranchGroup) {
	if group.branches.len == 0 {
		return
	}
	mut st := tc.ownership_state()
	for name, _ in group.base.owned_vars {
		mut cleared := true
		for branch in group.branches {
			if name in branch.owned_vars || name in branch.moved_vars {
				cleared = false
				break
			}
		}
		if cleared {
			st.owned_vars.delete(name)
			st.owned_var_types.delete(name)
			st.moved_vars.delete(name)
		}
	}
}

fn (mut tc TypeChecker) ownership_check_ident(id flat.NodeId, node flat.Node) {
	tc.ownership_release_passed_thread_handle(id, node)
	if tc.ownership_effects_disabled() {
		return
	}
	tc.ownership_check_expr(id)
}

fn (mut tc TypeChecker) ownership_check_expr(id flat.NodeId) {
	if tc.ownership_effects_disabled() {
		return
	}
	// `-autofree` retains V's legacy aliasing semantics. The moved-state data is
	// still useful for choosing one cleanup owner, but ordinary reads through a
	// previous alias remain valid until that cleanup runs.
	if tc.autofree_mode {
		tc.ownership_keep_read_assoc_base_fields(id)
		return
	}
	name := tc.ownership_expr_ident_name(id)
	if name.len == 0 {
		return
	}
	if moved := tc.ownership_moved_conflict(name) {
		// Call arguments are context-checked and can subsequently be resolved
		// again by the enclosing call. If this identifier is still inside the
		// exact enclosing expression that recorded its move, this is the same AST
		// use being revisited, not a second source-level use.
		if (moved.name == name && moved.info.is_fn_call && moved.info.move_pos == id)
			|| tc.ownership_move_site_contains(moved.info.move_pos, id) {
			return
		}
		tc.ownership_report_moved(moved.name, moved.info, id)
	}
}

fn (tc &TypeChecker) ownership_move_site_contains(move_pos flat.NodeId, id flat.NodeId) bool {
	if move_pos == id || !tc.valid_node_id(move_pos) || !tc.valid_node_id(id) {
		return false
	}
	return tc.ownership_node_contains(move_pos, id, 0)
}

fn (tc &TypeChecker) ownership_node_contains(root flat.NodeId, target flat.NodeId, depth int) bool {
	if depth > 128 || !tc.valid_node_id(root) {
		return false
	}
	node := tc.a.nodes[int(root)]
	for i in 0 .. node.children_count {
		child := tc.a.child(&node, i)
		if child == target || tc.ownership_node_contains(child, target, depth + 1) {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) ownership_after_decl_assign(lhs_id flat.NodeId, rhs_id flat.NodeId, lhs_type Type, assign_id flat.NodeId) {
	if tc.ownership_effects_disabled() {
		return
	}
	lhs_name := tc.ownership_lhs_name(lhs_id)
	if lhs_name.len == 0 {
		return
	}
	if lhs_name == '_' {
		if tc.autofree_mode {
			tc.ownership_check_expr(rhs_id)
			tc.ownership_note_discarded_expr_drop_types(rhs_id)
		} else {
			tc.ownership_consume_expr(rhs_id, 'blank identifier', assign_id)
		}
		return
	}
	defer {
		mut st := tc.ownership_state()
		if lhs_name in st.owned_vars {
			st.owned_vars[lhs_name] = lhs_id
			if tc.autofree_mode && tc.valid_node_id(assign_id) {
				index := tc.unsafe_map_pointer_lookup(assign_id)
				if index > 0 {
					st.map_fallbacks[int(lhs_id)] = index
				}
			}
		}
	}
	tc.ownership_note_decl(lhs_name)
	// A static handle outlives the scope, so it is not checked at the scope exit.
	if tc.valid_node_id(assign_id) && tc.a.node(assign_id).value != 'static' {
		tc.ownership_record_thread_handle(lhs_name, lhs_id, rhs_id, lhs_type)
	}
	if tc.valid_node_id(assign_id) && tc.a.node(assign_id).value == 'static' {
		mut static_st := tc.ownership_state()
		static_st.autofree_static_locals['${static_st.cur_fn}\x01${lhs_name}'] = true
	}
	// Record `local := &(index [as T])` so a later self-referential store `index = local`
	// (as `toml`'s array-of-tables append does) can skip destroying the storage it aliases.
	mut alias_st := tc.ownership_state()
	if target := tc.ownership_pointer_alias_target(rhs_id) {
		alias_st.pointer_index_aliases[lhs_name] = target
	} else {
		alias_st.pointer_index_aliases.delete(lhs_name)
	}
	if tc.ownership_assign_shadowing_same_name(lhs_name, rhs_id, lhs_type, assign_id) {
		tc.ownership_prepare_string_compound_binding(lhs_id, rhs_id, lhs_type, assign_id)
		tc.ownership_track_fn_value_binding(lhs_name, rhs_id)
		return
	}
	// An uncloneable handle stays owned by the enclosing struct. Treat a
	// local alias as a borrow before the ordinary field move adds a second drop.
	if tc.autofree_mode && unalias_type(lhs_type) is Struct && !tc.ownership_cur_fn_is_manualfree()
		&& tc.a.node(tc.ownership_unwrap_expr(rhs_id)).kind == .selector
		&& tc.ownership_type_requires_destruction(lhs_type)
		&& !tc.ownership_custom_drops_have_clone(lhs_type) {
		source := tc.ownership_expr_ident_name(tc.ownership_unwrap_expr(rhs_id))
		root := source.all_before('.')
		if source.contains('.') && root in alias_st.owned_vars {
			if owner := alias_st.owned_var_types.type_id(root) {
				if _ := tc.ownership_owned_storage_drop_target_for_type_name(owner) {
					tc.ownership_add_borrow(source, lhs_name, assign_id, false)
					return
				}
			}
		}
	}
	tc.ownership_assign_to_name(lhs_id, lhs_name, rhs_id, lhs_type, assign_id)
	tc.ownership_note_autofree_unsafe_alias(lhs_id, lhs_name, rhs_id)
	tc.ownership_prepare_string_compound_binding(lhs_id, rhs_id, lhs_type, assign_id)
	tc.ownership_track_fn_value_binding(lhs_name, rhs_id)
}

// ownership_note_autofree_unsafe_alias records a local that -autofree leaves non-owning
// because it was set from `unsafe { storage }`, such as `mut keys := unsafe { o.keys }`.
// The local shares the source's heap storage without a clone, so the source keeps it.
// Assigning another value to the local must not free the shared storage either.
fn (mut tc TypeChecker) ownership_note_autofree_unsafe_alias(lhs_id flat.NodeId, lhs_name string, rhs_id flat.NodeId) {
	if !tc.autofree_mode || lhs_name.len == 0 || lhs_name.contains_any('.[')
		|| tc.a.node(lhs_id).kind != .ident {
		return
	}
	mut st := tc.ownership_state()
	key := '${st.cur_fn}\x01${lhs_name}'
	if lhs_name !in st.owned_vars && tc.ownership_expr_is_unsafe_storage_read(rhs_id) {
		st.autofree_unsafe_aliases[key] = true
	} else {
		st.autofree_unsafe_aliases.delete(key)
	}
}

// ownership_expr_is_unsafe_storage_read reports whether `id` is an `unsafe` block whose
// value reads existing storage (a variable, field, element or dereference) instead of
// producing a new value.
fn (tc &TypeChecker) ownership_expr_is_unsafe_storage_read(id flat.NodeId) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.nodes[int(clean_id)]
	if node.kind != .block || node.value != 'unsafe' {
		return false
	}
	tail_id := tc.ownership_unwrap_expr(tc.branch_tail_expr_id(clean_id))
	if !tc.valid_node_id(tail_id) {
		return false
	}
	tail := tc.a.nodes[int(tail_id)]
	return tail.kind in [.ident, .selector, .index]
		|| (tail.kind == .prefix && tail.op == .mul)
}

// A conditional `+=` needs a binding that is safe to drop on either path. Acquire
// borrowed initial storage before the branch, so an untaken append cannot make
// the final cleanup destroy the caller's string.
fn (mut tc TypeChecker) ownership_prepare_string_compound_binding(lhs_id flat.NodeId, rhs_id flat.NodeId, typ Type, assign_id flat.NodeId) {
	if !tc.autofree_mode || unalias_type(typ) !is String || !tc.valid_node_id(assign_id)
		|| tc.a.node(lhs_id).kind != .ident {
		return
	}
	assignment := tc.a.nodes[int(assign_id)]
	if assignment.kind == .decl_assign && !tc.decl_lhs_is_mut(assignment, lhs_id) {
		return
	}
	name := tc.ownership_lhs_name(lhs_id)
	if name.len == 0 || name in tc.ownership_state().owned_vars
		|| !tc.ownership_scope_has_string_compound_assign(flat.NodeId(tc.cur_fn_node_id), name) {
		return
	}
	rhs_value_id := tc.ownership_unwrap_expr(rhs_id)
	if tc.a.node(rhs_value_id).kind != .string_literal
		&& !tc.ownership_string_interp_allocates(rhs_value_id)
		&& !tc.ownership_expr_creates_owned_value(rhs_id) {
		tc.ownership_state().borrowed_projection_actions[int(rhs_id)] = .clone_value
	}
	tc.ownership_release_borrower(name)
	tc.ownership_mark_owned(name, typ, assign_id)
}

fn (tc &TypeChecker) ownership_scope_has_string_compound_assign(id flat.NodeId, name string) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .assign && node.op == .plus_assign && node.children_count == 2
		&& tc.ownership_lhs_name(tc.a.child(node, 0)) == name {
		return true
	}
	for i in 0 .. node.children_count {
		if tc.ownership_scope_has_string_compound_assign(tc.a.child(node, i), name) {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) ownership_after_multi_return_decl_assign(lhs_ids []flat.NodeId, rhs_id flat.NodeId, rhs_type MultiReturn, assign_id flat.NodeId) {
	if tc.ownership_effects_disabled() {
		return
	}
	tc.ownership_after_multi_return_assign_impl(lhs_ids, rhs_id, rhs_type, assign_id, true)
}

fn (mut tc TypeChecker) ownership_after_multi_return_assign(lhs_ids []flat.NodeId, rhs_id flat.NodeId, rhs_type MultiReturn, assign_id flat.NodeId) {
	if tc.ownership_effects_disabled() {
		return
	}
	tc.ownership_after_multi_return_assign_impl(lhs_ids, rhs_id, rhs_type, assign_id, false)
}

fn ownership_multi_return_slot_key(id flat.NodeId, index int) u64 {
	return (u64(int(id)) << 32) | u64(index)
}

fn (tc &TypeChecker) ownership_multi_return_call_id(id flat.NodeId) flat.NodeId {
	mut current := tc.ownership_unwrap_expr(id)
	for tc.valid_node_id(current) {
		node := tc.a.node(current)
		if node.kind != .or_expr || node.children_count == 0 { break }
		current = tc.ownership_unwrap_expr(tc.a.child(node, 0))
	}
	return current
}

// Forwarding calls can look like temporary values while still borrowing a local.
// Transfer only storage whose construction is known to own its payload.
fn (mut tc TypeChecker) ownership_multi_return_argument_is_fresh(id flat.NodeId, depth int) bool {
	if depth > 16 || !tc.valid_node_id(id) { return false }
	clean_id := tc.ownership_unwrap_expr(id)
	node := tc.a.nodes[int(clean_id)]
	if node.kind == .field_init && node.children_count > 0 {
		return tc.ownership_multi_return_argument_is_fresh(tc.a.child(&node, 0), depth + 1)
	}
	if tc.ownership_expr_is_borrowed_projection(clean_id) { return true }
	typ := tc.resolve_type(clean_id)
	if typ is Unknown || typ is Pointer { return false }
	if !tc.ownership_type_requires_destruction(typ) || node.kind == .string_literal { return true }
	if node.kind in [.array_literal, .array_init, .map_init, .struct_init] {
		for i in 0 .. node.children_count {
			if !tc.ownership_multi_return_argument_is_fresh(tc.a.child(&node, i), depth + 1) {
				return false
			}
		}
		return true
	}
	if node.kind == .call {
		if tc.resolved_call_name(clean_id) == none {
			return tc.ownership_autofree_array_removal(clean_id)
		}
		sources := tc.ownership_call_result_source_args(clean_id)
		if sources.len > 0 {
			for source in sources {
				if !tc.ownership_multi_return_argument_is_fresh(source, depth + 1) { return false }
			}
			return true
		}
		if tc.ownership_state().ownership_fns[tc.ownership_call_name(clean_id)] { return true }
	}
	return tc.ownership_expr_creates_owned_value(clean_id)
}

fn (tc &TypeChecker) ownership_multi_return_alias_sources(fn_name string, index int) []OwnershipReturnParamDescendant {
	mut sources := []OwnershipReturnParamDescendant{}
	for slot in tc.ownership.ownership_fn_return_params[fn_name] {
		if slot.slot_idx == index {
			sources << OwnershipReturnParamDescendant{ param_idx: slot.param_idx, slot_idx: index }
		}
	}
	for desc in tc.ownership.ownership_fn_return_param_descs[fn_name] {
		if desc.slot_idx == index && desc.target_suffix == '' { sources << desc }
	}
	return sources
}

// Let one binding own each source, preferring a whole value over its fields.
// Copies of the other aliases must be staged before discarded outputs are freed.
fn (tc &TypeChecker) ownership_multi_return_alias_needs_copy(fn_name string, index int, source OwnershipReturnParamDescendant) bool {
	for slot in tc.ownership.ownership_fn_return_params[fn_name] {
		if slot.param_idx == source.param_idx && slot.slot_idx != index
			&& (source.source_suffix != '' || slot.slot_idx < index) {
			return true
		}
	}
	for desc in tc.ownership.ownership_fn_return_param_descs[fn_name] {
		if desc.param_idx != source.param_idx || desc.slot_idx == index || desc.target_suffix != '' {
			continue
		}
		if (desc.source_suffix == source.source_suffix && desc.slot_idx < index)
			|| (desc.source_suffix != source.source_suffix
				&& ownership_storage_suffix_contains(desc.source_suffix, source.source_suffix)) {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) ownership_multi_return_argument_is_retained(id flat.NodeId, depth int) bool {
	if depth > 16 || !tc.valid_node_id(id) { return false }
	if tc.ownership_expr_ident_name(id).len > 0 || tc.ownership_borrowed_name(id).len > 0 {
		return true
	}
	if tc.resolved_call_name(tc.ownership_unwrap_expr(id)) == none { return false }
	sources := tc.ownership_call_result_source_args(id)
	if sources.len == 0 { return false }
	for source in sources {
		if !tc.ownership_multi_return_argument_is_retained(source, depth + 1) { return false }
	}
	return true
}

// Prove that every successful return of this slot forwards an unchanged whole
// parameter. Unknown bodies and more complex forwarding stay conservative.
fn (tc &TypeChecker) ownership_return_slot_is_plain_parameter_forward(call_id flat.NodeId, slot int) bool {
	if slot < 0 {
		return false
	}
	name := tc.resolved_call_name(tc.ownership_unwrap_expr(call_id)) or {
		return false
	}
	decl_module := tc.fn_type_modules[name] or { tc.cur_module }
	decl := tc.visible_mutation_fn_decl(name, decl_module) or { return false }
	decl_id := flat.NodeId(decl.idx)
	if !tc.valid_node_id(decl_id) {
		return false
	}
	fn_node := tc.a.node(decl_id)
	if fn_node.kind != .fn_decl {
		return false
	}
	return_type := unalias_type(tc.fn_ret_types[name] or { return false })
	allow_failure := return_type is OptionType || return_type is ResultType
	payload := if return_type is OptionType {
		unalias_type(return_type.base_type)
	} else if return_type is ResultType {
		unalias_type(return_type.base_type)
	} else {
		return_type
	}
	mut arity := 1
	mut slot_type := payload
	if payload is MultiReturn {
		if slot >= payload.types.len {
			return false
		}
		arity = payload.types.len
		slot_type = unalias_type(payload.types[slot])
	} else if slot != 0 {
		return false
	}
	if slot_type is Unknown {
		return false
	}
	mut param_count := 0
	mut eligible_params := map[string]bool{}
	for i in 0 .. fn_node.children_count {
		param := tc.a.child_node(fn_node, i)
		if param.kind != .param {
			break
		}
		param_count++
		if param.value.len == 0 || param.is_mut || param.op == .amp
			|| tc.ownership_subtree_rebinds_parameter(decl_id, param.value) {
			continue
		}
		// A single-value method can implicitly copy its value receiver on return.
		// Such a result is not proof of a borrowed whole-parameter return.
		if arity == 1 && i == 0 && fn_node.value.contains('.') {
			continue
		}
		param_type := unalias_type(tc.parse_type(param.typ))
		if param_type is Unknown {
			continue
		}
		if semantic_types_equal(param_type, slot_type) {
			eligible_params[param.value] = true
		}
	}
	if eligible_params.len == 0 || param_count == int(fn_node.children_count) {
		return false
	}
	mut found_return := false
	for i in param_count .. int(fn_node.children_count) {
		found, safe := tc.ownership_plain_forward_returns(tc.a.child(fn_node, i),
			slot, arity, eligible_params, allow_failure)
		if !safe {
			return false
		}
		found_return = found_return || found
	}
	return found_return
}

// Return whether a successful value return was found and whether every visited
// path stays within the conservative whole-parameter forwarding proof.
fn (tc &TypeChecker) ownership_plain_forward_returns(id flat.NodeId, slot int, arity int, eligible_params map[string]bool, allow_failure bool) (bool, bool) {
	if !tc.valid_node_id(id) {
		return false, false
	}
	node := tc.a.node(id)
	if node.kind == .return_stmt {
		if allow_failure && node.children_count == 1 {
			value_id := tc.ownership_unwrap_expr(tc.a.child(node, 0))
			value := tc.a.node(value_id)
			if value.kind == .none_expr {
				return false, true
			}
			value_type := unalias_type(tc.resolve_type(value_id))
			if value_type is Interface
				&& value_type.source_type_id() in [
					ownership_source_ierror,
					ownership_source_builtin_ierror,
				] {
				return false, true
			}
		}
		if int(node.children_count) != arity || slot < 0 || slot >= arity {
			return true, false
		}
		value_id := tc.ownership_unwrap_expr(tc.a.child(node, slot))
		value := tc.a.node(value_id)
		if value.kind != .ident || !eligible_params[value.value] {
			return true, false
		}
		// Other returned expressions are evaluated too. Keep calls or mutations
		// in a sibling output from bypassing the conservative body proof.
		for i in 0 .. node.children_count {
			_, safe := tc.ownership_plain_forward_returns(tc.a.child(node, i),
				slot, arity, eligible_params, allow_failure)
			if !safe {
				return true, false
			}
		}
		return true, true
	}
	if node.kind in [
		.fn_decl,
		.fn_literal,
		.lambda_expr,
		.defer_stmt,
		.assign,
		.selector_assign,
		.index_assign,
		.call,
	] {
		return false, false
	}
	if node.kind == .block && node.value == 'unsafe' {
		return false, false
	}
	if node.kind == .prefix && node.op == .amp {
		return false, false
	}
	mut found_return := false
	for i in 0 .. node.children_count {
		found, safe := tc.ownership_plain_forward_returns(tc.a.child(node, i),
			slot, arity, eligible_params, allow_failure)
		if !safe {
			return false, false
		}
		found_return = found_return || found
	}
	return found_return, true
}

// Report whether a returned slot aliases an argument, and whether it needs a copy.
fn (mut tc TypeChecker) ownership_multi_return_alias_source(id flat.NodeId, index int) (bool, bool) {
	call_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(call_id) { return false, false }
	call := tc.a.nodes[int(call_id)]
	if call.kind != .call { return false, false }
	fn_name := tc.ownership_call_name(call_id)
	sources := tc.ownership_multi_return_alias_sources(fn_name, index)
	if sources.len > 0 && !tc.ownership_return_slot_is_plain_parameter_forward(call_id, index) {
		tc.record_error(.assignment_mismatch, 'cannot infer independent ownership of this multi-return alias; return independent copies on every successful path', id)
		return true, true
	}
	mut source_keys := map[string]bool{}
	mut fresh := map[int]bool{}
	for source in sources {
		arg_id := tc.ownership_call_arg_for_return_param(call_id, call, source.param_idx) or { continue }
		source_keys['${source.param_idx}:${source.source_suffix}'] = true
		fresh[source.param_idx] = tc.ownership_multi_return_argument_is_fresh(arg_id, 0)
		if !fresh[source.param_idx] && !tc.ownership_multi_return_argument_is_retained(arg_id, 0) {
			tc.record_error(.assignment_mismatch, 'cannot infer ownership of a multi-return temporary argument; bind the argument to a local variable', id)
			return true, true
		}
	}
	if source_keys.len > 1 && fresh.values().any(it) {
		tc.record_error(.assignment_mismatch, 'cannot infer ownership of ambiguous multi-return temporary aliases; bind the arguments to local variables', id)
		return true, true
	}
	for source in sources {
		if !fresh[source.param_idx]
			|| tc.ownership_multi_return_alias_needs_copy(fn_name, index, source) {
			return true, true
		}
	}
	return sources.len > 0, false
}

// ownership_multi_return_slot_is_owned reports cleanup captured during lexical checking.
pub fn (tc &TypeChecker) ownership_multi_return_slot_is_owned(id flat.NodeId, index int) bool {
	return tc.ownership != unsafe { nil }
		&& tc.ownership.multi_return_owned_slots[ownership_multi_return_slot_key(id, index)]
}

// ownership_multi_return_slot_needs_clone reports aliases requiring independent storage.
pub fn (tc &TypeChecker) ownership_multi_return_slot_needs_clone(id flat.NodeId, index int) bool {
	return tc.ownership != unsafe { nil }
		&& (tc.ownership.multi_return_clone_slots[ownership_multi_return_slot_key(id, index)]
			|| tc.ownership.multi_return_clone_slots[ownership_multi_return_slot_key(tc.ownership_unwrap_expr(id), index)])
}

fn (mut tc TypeChecker) ownership_after_multi_return_assign_impl(lhs_ids []flat.NodeId, rhs_id flat.NodeId, rhs_type MultiReturn, assign_id flat.NodeId, is_decl bool) {
	if tc.ownership_effects_disabled() {
		return
	}
	if !is_decl {
		tc.ownership_note_unowned_multi_reassignment(lhs_ids, rhs_type.types)
	}
	// Guards retain an Option/Result RHS and have separate slot/drop metadata.
	// Reassignments keep their existing move and replacement rules.
	track_slots := tc.autofree_mode && is_decl && tc.ownership_expr_is_multi_return(rhs_id)
	call_id := if track_slots {
		tc.ownership_multi_return_call_id(rhs_id)
	} else {
		tc.ownership_unwrap_expr(rhs_id)
	}
	if track_slots && tc.valid_node_id(call_id) && tc.a.node(call_id).kind == .call
		&& tc.resolved_call_name(call_id) == none {
		for typ in rhs_type.types {
			if tc.ownership_type_requires_destruction(typ) {
				tc.record_error(.assignment_mismatch, 'cannot infer independent ownership of this multi-return call; use a resolved function for outputs that require destruction', rhs_id)
				return
			}
		}
	}
	fn_name := tc.ownership_call_name(call_id)
	owned_slots := tc.ownership_state().ownership_fn_return_slots[fn_name] or { []int{} }
	return_param_slots := tc.ownership_state().ownership_fn_return_params[fn_name] or {
		[]OwnershipReturnParamSlot{}
	}
	rhs_node_id := tc.ownership_unwrap_expr(rhs_id)
	mut multi_value_source := rhs_id
	mut fallback_owned_slots := map[int]bool{}
	mut independent_slots := map[int]bool{}
	mut wrapped := false
	if tc.valid_node_id(rhs_node_id) {
		call_node := tc.a.nodes[int(rhs_node_id)]
		if call_node.kind == .or_expr && call_node.children_count > 1 {
			multi_value_source = tc.a.child(&call_node, 1)
			wrapped = true
		}
	}
	if groups := tc.multi_expr_tail_value_groups(multi_value_source, lhs_ids.len, false) {
		for group in groups {
			for i, value_id in group {
				value_id_unwrapped := tc.ownership_unwrap_expr(value_id)
				if tc.valid_node_id(value_id_unwrapped) {
					_ = tc.ownership_clone_field_of_dropped_local(value_id, value_id_unwrapped,
						tc.ownership_expr_ident_name(value_id_unwrapped))
				}
				action := tc.ownership_borrowed_projection_action(value_id, assign_id)
				if action == .not_borrowed && tc.autofree_mode && i < lhs_ids.len
					&& i < rhs_type.types.len && tc.a.node(lhs_ids[i]).kind == .ident
					&& tc.ownership_lhs_name(lhs_ids[i]) != '_'
					&& tc.ownership_type_is_owned(rhs_type.types[i]) {
					tc.ownership_clone_retained_tuple_projection(value_id, lhs_ids, assign_id)
				}
				if tc.autofree_mode && !is_decl && i < lhs_ids.len && i < rhs_type.types.len {
					tc.ownership_clone_multi_assign_named_value(value_id, lhs_ids, i,
						rhs_type.types[i])
				}
				if track_slots && i < rhs_type.types.len
					&& tc.ownership_type_requires_destruction(rhs_type.types[i]) {
					// A named fallback or a call returning it retains its source storage.
					has_alias, retained_alias := tc.ownership_multi_return_alias_source(value_id, 0)
					copy_value := tc.ownership_expr_ident_name(value_id).len > 0 || retained_alias
					if copy_value && tc.ownership_borrowed_copy_missing_clone(value_id, rhs_type.types[i]) == none {
						tc.ownership_state().borrowed_projection_actions[int(value_id)] = .clone_value
						fallback_owned_slots[i] = true
					} else {
						value := tc.a.node(tc.ownership_unwrap_expr(value_id))
						fallback_owned_slots[i] = fallback_owned_slots[i] || has_alias
							|| tc.ownership_multi_return_argument_is_fresh(value_id, 0)
							|| value.kind in [.array_literal, .array_init, .map_init, .struct_init,
								.assoc]
							|| tc.ownership_type_is_owned(rhs_type.types[i])
					}
				}
			}
		}
	}
	for i, lhs_id in lhs_ids {
		if i >= rhs_type.types.len {
			continue
		}
		mut owns_param := false
		if track_slots && tc.ownership_type_requires_destruction(rhs_type.types[i])
			&& tc.ownership_borrowed_copy_missing_clone(call_id, rhs_type.types[i]) == none {
			has_alias, retained_alias := tc.ownership_multi_return_alias_source(call_id, i)
			owns_param = has_alias
			if retained_alias {
				// Copy an alias of retained storage before joining an `or` fallback.
				// A fresh temporary argument can transfer its original allocation.
				clone_source := if wrapped { call_id } else { rhs_id }
				tc.ownership_state().multi_return_clone_slots[ownership_multi_return_slot_key(clone_source, i)] = true
			}
		}
		independent := owns_param || i in owned_slots || tc.ownership_type_is_owned(rhs_type.types[i])
		if track_slots {
			independent_slots[i] = independent
		}
		owns_slot := independent || fallback_owned_slots[i]
		if track_slots && owns_slot {
			tc.ownership_state().multi_return_owned_slots[ownership_multi_return_slot_key(rhs_id, i)] = true
		}
		lhs_name := tc.ownership_lhs_name(lhs_id)
		if lhs_name.len == 0 || lhs_name == '_' {
			continue
		}
		if is_decl {
			tc.ownership_note_decl(lhs_name)
		} else {
			tc.ownership_check_reassign(lhs_name, assign_id)
		}
		tc.ownership_release_borrower(lhs_name)
		{
			mut st := tc.ownership_state()
			st.moved_vars.delete(lhs_name)
		}
		tc.ownership_drop_pending_branch_moves(lhs_name)
		tc.ownership_clear_descendant_state(lhs_name)
		if owns_slot {
			tc.ownership_mark_owned(lhs_name, rhs_type.types[i], assign_id)
			continue
		}
		marked_return_desc := tc.ownership_mark_return_descendants_from_call(lhs_name, fn_name, i, assign_id)
		mut marked_from_param := false
		mut marked_param_desc := false
		if !tc.valid_node_id(call_id) {
			marked_from_param = false
		} else {
			call_node := tc.a.nodes[int(call_id)]
			if call_node.kind == .call {
				marked_param_desc = tc.ownership_mark_return_param_descendants_from_call(lhs_name, call_id, call_node, fn_name, i, assign_id)
				for slot in return_param_slots {
					if slot.slot_idx == i
						&& tc.ownership_mark_from_return_param(lhs_name, call_id, call_node, fn_name, slot.param_idx, assign_id) {
						marked_from_param = true
						break
					}
				}
			}
		}
		if !marked_from_param && !marked_return_desc && !marked_param_desc {
			mut st := tc.ownership_state()
			st.owned_vars.delete(lhs_name)
			st.owned_var_types.delete(lhs_name)
		}
	}
	if !track_slots {
		return
	}
	mut drops_owned_slot := false
	for i, lhs_id in lhs_ids {
		if tc.ownership_lhs_name(lhs_id) == '_'
			&& tc.ownership_multi_return_slot_is_owned(rhs_id, i) {
			drops_owned_slot = true
			break
		}
	}
	mut shared_slots := []int{}
	for i, lhs_id in lhs_ids {
		if i >= rhs_type.types.len || independent_slots[i]
			|| !tc.ownership_type_requires_destruction(rhs_type.types[i]) {
			continue
		}
		// A fallback owner also needs an independent value on success, even for `_`.
		needs_owner := fallback_owned_slots[i]
		retained_view := drops_owned_slot && tc.ownership_lhs_name(lhs_id) != '_'
		if !needs_owner && !retained_view {
			continue
		}
		if bad_type := tc.ownership_borrowed_copy_missing_clone(call_id, rhs_type.types[i]) {
			if needs_owner {
				tc.record_error(.assignment_mismatch, 'cannot copy borrowed `${rhs_type.types[i].name()}` value: `${bad_type}` requires ownership destruction but has no compatible `clone()` method; implement `IClone` or use a pointer', rhs_id)
				return
			}
			// Without a safe copy, keep discarded owners alive for their retained views.
			for j, discarded_id in lhs_ids {
				if tc.ownership_lhs_name(discarded_id) == '_' {
					tc.ownership_state().multi_return_owned_slots.delete(ownership_multi_return_slot_key(rhs_id, j))
				}
			}
			return
		}
		shared_slots << i
	}
	// Return summaries do not always identify views into another returned local.
	// Copy them before a discarded owner is destroyed, or before joining an owned fallback.
	for i in shared_slots {
		clone_source := if wrapped { call_id } else { rhs_id }
		tc.ownership_state().multi_return_clone_slots[ownership_multi_return_slot_key(clone_source, i)] = true
		tc.ownership_state().multi_return_owned_slots[ownership_multi_return_slot_key(rhs_id, i)] = true
		name := tc.ownership_lhs_name(lhs_ids[i])
		if name != '_' {
			tc.ownership_release_borrower(name)
			tc.ownership_clear_descendant_state(name)
			tc.ownership_mark_owned(name, rhs_type.types[i], assign_id)
		}
	}
	// A discarded owned slot is destroyed by the lowered assignment, so its
	// destructor must stay reachable even though no named local survives.
	for i, lhs_id in lhs_ids {
		if i < rhs_type.types.len && tc.ownership_lhs_name(lhs_id) == '_'
			&& tc.ownership_multi_return_slot_is_owned(rhs_id, i) {
			tc.ownership_note_drop_types(tc.ownership_state().cur_fn, [
				OwnershipDropEntry{
					type_name: rhs_type.types[i].source_type_id()
				},
			])
		}
	}
}

// ownership_clone_multi_assign_named_value copies a named branch value of a multi-value
// reassignment (`x, y = if c { p := ...; p, q } else { ... }`). The named local keeps its
// own cleanup, at the end of its branch or scope, so the target must not share its storage.
// A value naming one of the targets keeps the existing move bookkeeping, as in a swap.
fn (mut tc TypeChecker) ownership_clone_multi_assign_named_value(value_id flat.NodeId, lhs_ids []flat.NodeId, idx int, typ Type) {
	lhs_name := tc.ownership_lhs_name(lhs_ids[idx])
	if lhs_name.len == 0 || lhs_name == '_' || !tc.ownership_type_requires_destruction(typ) {
		return
	}
	name := tc.ownership_expr_ident_name(value_id)
	if name.len == 0 {
		return
	}
	for lhs_id in lhs_ids {
		target := tc.ownership_lhs_name(lhs_id)
		if target.len > 0 && ownership_storage_keys_overlap(name, target) {
			return
		}
	}
	if action := tc.ownership.borrowed_projection_actions[int(value_id)] {
		if action != .not_borrowed {
			return
		}
	}
	if tc.ownership_borrowed_copy_missing_clone(value_id, typ) != none {
		return
	}
	tc.ownership_state().borrowed_projection_actions[int(value_id)] = .clone_value
}

// An owned tuple binding must not share a field with an aggregate that is still dropped.
fn (mut tc TypeChecker) ownership_clone_retained_tuple_projection(id flat.NodeId, lhs_ids []flat.NodeId, pos flat.NodeId) {
	name := tc.ownership_expr_ident_name(id)
	if !name.contains_any('.[') {
		return
	}
	root := name.all_before('.').all_before('[')
	// Overlapping tuple assignments retain their existing move bookkeeping.
	for lhs_id in lhs_ids {
		if tc.ownership_lhs_name(lhs_id) == root {
			return
		}
	}
	if tc.ownership_live_drop_entry(root) == none {
		return
	}
	typ := tc.resolve_type(id)
	if !tc.ownership_type_requires_destruction(typ) {
		return
	}
	mut action := OwnershipBorrowedProjectionAction.clone_value
	if bad_type := tc.ownership_borrowed_copy_missing_clone(id, typ) {
		tc.record_error(.assignment_mismatch, 'cannot copy borrowed `${typ.name()}` value: `${bad_type}` requires ownership destruction but has no compatible `clone()` method; implement `IClone` or use a pointer', pos)
		action = .reject_copy
	}
	// Keep an option conversion as the clone boundary, so its payload is copied once.
	tc.ownership_state().borrowed_projection_actions[int(id)] = action
}

// ownership_note_unowned_reassignment records that the assignment `at` must not drop the
// previous value of `lhs_name`, when another value owns its storage. `at` is the assignment
// itself, or the target node of one value of a multiple assignment.
fn (mut tc TypeChecker) ownership_note_unowned_reassignment(lhs_name string, lhs_type Type, at flat.NodeId) {
	// Reinitializing a fully moved local must not destroy its old bits: that
	// storage now belongs to the move destination. Record the assignment for
	// lowering before `ownership_assign_to_name` installs the new value.
	if !tc.ownership_storage_participates(lhs_name) {
		// A borrowed string header does not own its previous backing storage. Preserve
		// that fact before assignment releases the old binding's source loan.
		if unalias_type(lhs_type) is String {
			if _ := tc.ownership_borrowed_alias_source(lhs_name, false) {
				tc.ownership_state().skip_drop_before_assign[int(at)] = true
			}
		}
		// A local set from `unsafe { o.field }` shares storage the source still owns.
		if tc.autofree_mode && tc.ownership_type_requires_destruction(lhs_type) {
			mut st := tc.ownership_state()
			if st.autofree_unsafe_aliases['${st.cur_fn}\x01${lhs_name}'] {
				st.skip_drop_before_assign[int(at)] = true
			}
		}
		if moved := tc.ownership_moved_conflict(lhs_name) {
			// Dynamic indexes collapse to `[*]`, so equal ownership names do not prove that
			// the assignment targets the slot that was moved and cleared. Dropping a cleared
			// same-slot value is safe; suppress the drop only for an exact static slot.
			if moved.name == lhs_name && !ownership_storage_key_has_dynamic_index(lhs_name) {
				tc.ownership_state().skip_drop_before_assign[int(at)] = true
			}
		}
	} else if !tc.autofree_mode && lhs_name.contains('.')
		&& !ownership_storage_key_has_dynamic_index(lhs_name) && lhs_name in tc.ownership_state().moved_vars {
		// A field moved out of a still-owned struct is reinitialized. Its old bits
		// belong to the move destination, so the replacement must not destroy them.
		tc.ownership_state().skip_drop_before_assign[int(at)] = true
	}
}

// ownership_index_assign_target_is_owned_array reports whether `lhs_id` indexes an
// owned array (rather than a map or a container reached through a pointer), so
// overwriting its element can drop the previous value.
fn (tc &TypeChecker) ownership_index_assign_target_is_owned_array(lhs_id flat.NodeId) bool {
	if !tc.valid_node_id(lhs_id) {
		return false
	}
	mut base_id := lhs_id
	for _ in 0 .. 16 {
		node := tc.a.node(base_id)
		if node.kind != .index || node.value == 'range' || node.children_count == 0 {
			break
		}
		base_id = tc.a.child(node, 0)
	}
	if base_id == lhs_id {
		return false
	}
	base := unalias_type(unwrap_pointer(tc.resolve_type(base_id)))
	return base is Array || base is ArrayFixed
}

fn (mut tc TypeChecker) ownership_after_assign(lhs_id flat.NodeId, rhs_id flat.NodeId, lhs_type Type, rhs_type Type, op flat.Op, assign_id flat.NodeId) {
	if tc.ownership_effects_disabled() {
		return
	}
	lhs_name := tc.ownership_lhs_name(lhs_id)
	if op != .assign {
		if lhs_name.len > 0 {
			tc.ownership_check_expr(lhs_id)
			tc.ownership_check_reassign(lhs_name, assign_id)
			if tc.autofree_mode && op == .plus_assign && unalias_type(lhs_type) is String
				&& tc.a.node(lhs_id).kind == .ident {
				// Concatenation replaces the binding with a new allocation. A borrowed
				// previous value remains with its source, but the replacement is ours.
				if !tc.ownership_storage_participates(lhs_name) {
					tc.ownership_state().skip_drop_before_assign[int(assign_id)] = true
				}
				tc.ownership_release_borrower(lhs_name)
				tc.ownership_drop_pending_branch_moves(lhs_name)
				tc.ownership_mark_owned(lhs_name, lhs_type, assign_id)
			} else {
				tc.ownership_after_struct_compound_assign(lhs_id, lhs_name, lhs_type, op, assign_id)
			}
		}
		return
	}
	if tc.autofree_mode && tc.ownership_type_is_custom_drop_struct(lhs_type)
		&& (tc.a.node(lhs_id).kind == .selector
			|| tc.ownership_index_assign_target_is_owned_array(lhs_id)) {
		mut field_st := tc.ownership_state()
		field_type := unalias_type(lhs_type).source_type_id()
		field_st.field_drop_assigns[int(assign_id)] = field_type
		// Lowering can call the destructor even if no other value of the type is dropped.
		// Unused functions are removed before ownership_prepare_field_drops decides that.
		tc.ownership_note_drop_types(field_st.cur_fn, [
			OwnershipDropEntry{
				type_name: field_type
			},
		])
	}
	if lhs_name.len == 0 {
		tc.ownership_consume_expr(rhs_id, 'assignment target', assign_id)
		return
	}
	if lhs_name == '_' {
		if tc.autofree_mode {
			tc.ownership_check_expr(rhs_id)
			tc.ownership_note_discarded_expr_drop_types(rhs_id)
		} else {
			tc.ownership_consume_expr(rhs_id, 'blank identifier', assign_id)
		}
		return
	}
	if alias_source := tc.ownership_borrowed_alias_source(lhs_name, true) {
		// Replacing a mutable loop binding with a read from its own container
		// can alias the slot being replaced; lowering must not drop before storing.
		if tc.ownership_expr_moves_named_storage(rhs_id, alias_source) {
			tc.ownership_state().skip_drop_before_assign[int(assign_id)] = true
		}
	}
	if tc.autofree_mode {
		mut st := tc.ownership_state()
		if tc.valid_node_id(assign_id) && tc.a.node(lhs_id).kind == .ident
			&& tc.ownership_type_requires_destruction(lhs_type) {
			index := tc.unsafe_map_pointer_lookup(assign_id)
			if index > 0 {
				st.map_fallbacks[int(rhs_id)] = index
			}
		}
		if pos := st.owned_vars[lhs_name] {
			if index := st.map_fallbacks[int(pos)] {
				st.map_fallbacks[int(lhs_id)] = index
			}
		}
	}
	tc.ownership_note_unowned_reassignment(lhs_name, lhs_type, assign_id)
	assignment_type := tc.ownership_assignment_type(lhs_type, rhs_type)
	if tc.ownership_type_requires_destruction(assignment_type)
		&& tc.ownership_rhs_borrows_indexed_storage(rhs_id) {
		tc.ownership_state().borrowed_storage_clone_reads[int(rhs_id)] = true
	}
	// Track `local := &(index [as T])` so a later store from that local is cloned before the
	// possibly overlapping target is destroyed. Drop any stale alias when the name is
	// reassigned to something else.
	mut alias_st := tc.ownership_state()
	if target := tc.ownership_pointer_alias_target(rhs_id) {
		alias_st.pointer_index_aliases[lhs_name] = target
	} else {
		alias_st.pointer_index_aliases.delete(lhs_name)
	}
	tc.ownership_check_reassign(lhs_name, assign_id)
	tc.ownership_assign_to_name(lhs_id, lhs_name, rhs_id, assignment_type, assign_id)
	tc.ownership_note_autofree_unsafe_alias(lhs_id, lhs_name, rhs_id)
	tc.ownership_prepare_string_compound_binding(lhs_id, rhs_id, assignment_type, assign_id)
	tc.ownership_track_fn_value_binding(lhs_name, rhs_id)
}

// ownership_reject_value_drop_interface_receiver rejects a value-receiver method
// dispatched through an interface when a concrete implementer has an explicit Drop.
// The dispatcher passes a shallow copy of the boxed payload, so the callee and the
// interface box would both destroy it. Boxing does not move the payload out of the
// box, so such a type needs a reference receiver instead.
fn (mut tc TypeChecker) ownership_reject_value_drop_interface_receiver(recv_id flat.NodeId, recv_type Type, method string) bool {
	clean := unalias_type(unwrap_all_pointers(recv_type))
	if clean !is Interface {
		return false
	}
	iface_id := clean.source_type_id()
	for impl_id in tc.interface_impl_names(iface_id) {
		if impl_id in tc.interface_names {
			continue
		}
		method_key := tc.concrete_method_signature_key(impl_id, method) or { continue }
		params := tc.fn_param_types[method_key] or { continue }
		if params.len == 0 || params[0] is Pointer {
			continue
		}
		receiver_type := params[0]
		if tc.ownership_type_has_explicit_drop(receiver_type.source_type_id()) {
			tc.record_error(.call_arg_mismatch, 'cannot call method `${method}` with a value receiver through interface `${clean.name()}`: `${receiver_type.name()}` implements `Drop`; declare the method with a reference receiver', recv_id)
			return true
		}
	}
	return false
}

// ownership_after_operator_infix records how a user-defined operator overload
// consumes its operands. The transform lowers `a.r < b.r` to a call of a method
// whose by-value parameters are owned and dropped by the callee, but the infix
// itself never goes through the call-argument ownership rules. An operand that
// stays owned by its source is therefore marked for an independent clone, or
// rejected when its type cannot provide one.
fn (mut tc TypeChecker) ownership_after_operator_infix(lhs_id flat.NodeId, rhs_id flat.NodeId, op flat.Op, lhs_type Type) {
	if tc.ownership_effects_disabled() || tc.autofree_mode {
		return
	}
	// Operator overloads only exist for structs, aliases and sum types.
	if lhs_type !is Alias {
		clean_lhs := unalias_type(unwrap_pointer(lhs_type))
		if clean_lhs !is Struct && clean_lhs !is SumType {
			return
		}
	}
	// The transform synthesizes `>`, `<=`, `>=` and `!=` from the operator of a
	// sibling form, so the same fallback has to select the signature here.
	signature := tc.infix_operator_signature(op, lhs_type) or {
		fallback := match op {
			.gt, .ge, .le { flat.Op.lt }
			.ne { flat.Op.eq }
			else { return }
		}
		tc.infix_operator_signature(fallback, lhs_type) or { return }
	}
	info := tc.call_info(signature.name, true)
	if info.params.len < 2 {
		return
	}
	// `>`, `<=` (and the alias forms lowered through `<`) swap the operands.
	reverse := op in [.gt, .le]
	if reverse {
		tc.ownership_mark_operator_operand(lhs_id, 1, info.params[1], signature.name)
		tc.ownership_mark_operator_operand(rhs_id, 0, info.params[0], signature.name)
	} else {
		tc.ownership_mark_operator_operand(lhs_id, 0, info.params[0], signature.name)
		tc.ownership_mark_operator_operand(rhs_id, 1, info.params[1], signature.name)
	}
}

// ownership_mark_operator_operand clones or rejects a destructible operand that is
// passed to a by-value operator parameter while its source storage stays alive. The
// callee must actually own the parameter: a type with a Drop implementation always
// does, while for other types only the callee's ownership summary knows.
fn (mut tc TypeChecker) ownership_mark_operator_operand(operand_id flat.NodeId, param_idx int, param Type, call_name string) {
	if param is Pointer {
		return
	}
	// A fresh value has no other owner: the callee keeps the only copy.
	if tc.ownership_expr_creates_owned_value(operand_id) {
		return
	}
	typ := tc.resolve_type(operand_id)
	if !tc.ownership_type_requires_destruction(typ) {
		return
	}
	if !tc.ownership_type_requires_drop(typ)
		&& !tc.ownership_call_param_takes_ownership(call_name, param_idx, '', param) {
		return
	}
	_ = tc.ownership_projection_action(operand_id, operand_id, true)
}

// ownership_check_string_interp_part marks a borrowed aggregate interpolation
// part for cloning when its auto-str conversion takes the value by value. The
// generated `str()` call owns and destroys its parameter, so the part must not be
// a shallow copy of storage that its owner still drops. A Drop value without a
// compatible `clone()` is rejected instead.
fn (mut tc TypeChecker) ownership_check_string_interp_part(expr_id flat.NodeId) {
	if tc.ownership_effects_disabled() || tc.autofree_mode {
		return
	}
	typ := tc.resolve_type(expr_id)
	if !tc.ownership_type_requires_destruction(typ) {
		return
	}
	clean := unalias_type(typ)
	if clean is Struct || clean is SumType {
		// A fresh value has no other owner: the str() call keeps the only copy.
		if tc.ownership_expr_creates_owned_value(expr_id) {
			return
		}
		// A pointer-receiver str() borrows the part; only a by-value conversion
		// makes the callee own a copy.
		mut owns_param := tc.ownership_type_requires_drop(typ)
		if method := tc.concrete_method_signature_key(clean.source_type_id(), 'str') {
			params := tc.fn_param_types[method] or { []Type{} }
			if params.len > 0 && params[0] is Pointer {
				return
			}
			if !owns_param && params.len > 0 {
				owns_param = tc.ownership_call_param_takes_ownership(method, 0, '',
					params[0])
			}
		}
		if !owns_param {
			return
		}
		_ = tc.ownership_projection_action(expr_id, expr_id, true)
	}
}

fn (mut tc TypeChecker) ownership_after_struct_compound_assign(lhs_id flat.NodeId, lhs_name string, lhs_type Type, op flat.Op, assign_id flat.NodeId) {
	if !tc.autofree_mode || tc.a.node(lhs_id).kind != .ident
		|| !tc.ownership_type_requires_destruction(lhs_type) {
		return
	}
	if !tc.ownership_storage_participates(lhs_name) {
		// The old bits may still belong to another binding. A conditional replacement
		// cannot acquire an unconditional scope-exit drop for that borrowed value.
		tc.ownership_state().skip_drop_before_assign[int(assign_id)] = true
		return
	}
	infix_op := compound_assignment_infix_op(op) or { return }
	signature := tc.infix_operator_signature(infix_op, lhs_type) or { return }
	if !tc.ownership_fn_returns_fresh_owned(signature.name) {
		return
	}
	tc.ownership_release_borrower(lhs_name)
	tc.ownership_clear_descendant_state(lhs_name)
	tc.ownership_mark_owned(lhs_name, lhs_type, assign_id)
}

fn (tc &TypeChecker) ownership_assignment_type(lhs_type Type, rhs_type Type) Type {
	if lhs_type is Unknown || lhs_type is Void
		|| (!tc.ownership_type_is_owned(lhs_type) && tc.ownership_type_is_owned(rhs_type)) {
		return rhs_type
	}
	return lhs_type
}

// ownership_note_unowned_multi_reassignment calls ownership_note_unowned_reassignment for each
// named target of a multiple assignment, before its values move into the targets.
fn (mut tc TypeChecker) ownership_note_unowned_multi_reassignment(lhs_ids []flat.NodeId, lhs_types []Type) {
	for i, lhs_id in lhs_ids {
		lhs_name := tc.ownership_lhs_name(lhs_id)
		if i < lhs_types.len && lhs_name.len > 0 && lhs_name != '_' {
			tc.ownership_note_unowned_reassignment(lhs_name, lhs_types[i], lhs_id)
		}
	}
}

fn (mut tc TypeChecker) ownership_after_assign_pairs(lhs_ids []flat.NodeId, rhs_ids []flat.NodeId, lhs_types []Type, rhs_types []Type, op flat.Op, assign_id flat.NodeId) {
	if lhs_ids.len <= 1 || op != .assign {
		for i, lhs_id in lhs_ids {
			if i >= rhs_ids.len || i >= lhs_types.len || i >= rhs_types.len {
				continue
			}
			tc.ownership_after_assign(lhs_id, rhs_ids[i], lhs_types[i], rhs_types[i], op, assign_id)
		}
		return
	}
	mut temp_names := []string{cap: lhs_ids.len}
	mut pointer_alias_targets := []string{len: lhs_ids.len}
	mut has_pointer_alias_target := []bool{len: lhs_ids.len}
	tc.ownership_note_unowned_multi_reassignment(lhs_ids, lhs_types)
	for i, lhs_id in lhs_ids {
		if i >= rhs_ids.len || i >= lhs_types.len {
			temp_names << ''
			continue
		}
		lhs_name := tc.ownership_lhs_name(lhs_id)
		if lhs_name.len == 0 {
			tc.ownership_consume_expr(rhs_ids[i], 'assignment target', assign_id)
			temp_names << ''
			continue
		}
		if lhs_name == '_' {
			if tc.autofree_mode {
				tc.ownership_check_expr(rhs_ids[i])
				tc.ownership_note_discarded_expr_drop_types(rhs_ids[i])
			} else {
				tc.ownership_consume_expr(rhs_ids[i], 'blank identifier', assign_id)
			}
			temp_names << ''
			continue
		}
		if tc.ownership_type_requires_destruction(lhs_types[i])
			&& tc.ownership_rhs_borrows_indexed_storage(rhs_ids[i]) {
			tc.ownership_state().borrowed_storage_clone_reads[int(rhs_ids[i])] = true
		}
		if target := tc.ownership_pointer_alias_target(rhs_ids[i]) {
			pointer_alias_targets[i] = target
			has_pointer_alias_target[i] = true
		}
		temp_name := tc.ownership_multi_assign_temp_name(assign_id, i)
		tc.ownership_assign_to_name(lhs_id, temp_name, rhs_ids[i], lhs_types[i], assign_id)
		temp_names << temp_name
	}
	for i, lhs_id in lhs_ids {
		if i >= temp_names.len || i >= rhs_ids.len || i >= lhs_types.len {
			continue
		}
		lhs_name := tc.ownership_lhs_name(lhs_id)
		if lhs_name.len == 0 || lhs_name == '_' {
			continue
		}
		tc.ownership_check_reassign(lhs_name, assign_id)
		tc.ownership_commit_multi_assign_temp(temp_names[i], lhs_name, assign_id)
		tc.ownership_track_fn_value_binding(lhs_name, rhs_ids[i])
		tc.ownership_note_autofree_unsafe_alias(lhs_id, lhs_name, rhs_ids[i])
		mut alias_st := tc.ownership_state()
		if has_pointer_alias_target[i] {
			alias_st.pointer_index_aliases[lhs_name] = pointer_alias_targets[i]
		} else {
			alias_st.pointer_index_aliases.delete(lhs_name)
		}
	}
	for temp_name in temp_names {
		tc.ownership_clear_temp_storage(temp_name)
	}
}

fn (mut tc TypeChecker) ownership_multi_assign_temp_name(assign_id flat.NodeId, idx int) string {
	return '${tc.ownership_state().cur_fn}__multi_assign_${int(assign_id)}_${idx}'
}

fn (mut tc TypeChecker) ownership_commit_multi_assign_temp(temp_name string, lhs_name string, assign_id flat.NodeId) {
	if temp_name == '' || lhs_name == '' {
		return
	}
	if _ := tc.ownership_borrowed_alias_source(lhs_name, true) {
		return
	}
	tc.ownership_release_borrower(lhs_name)
	mut st := tc.ownership_state()
	st.moved_vars.delete(lhs_name)
	tc.ownership_drop_pending_branch_moves(lhs_name)
	tc.ownership_clear_descendant_state(lhs_name)
	if length := st.array_lengths[temp_name] {
		st.array_lengths[lhs_name] = length
	} else {
		st.array_lengths.delete(lhs_name)
	}
	mut marked := false
	if temp_name in st.owned_vars {
		type_name := tc.ownership_type_name_for_var(temp_name)
		tc.ownership_mark_owned_name(lhs_name, type_name, assign_id)
		marked = true
	}
	for owned_name in tc.ownership_owned_descendant_names(temp_name) {
		suffix := owned_name[temp_name.len..]
		tc.ownership_mark_owned_name(lhs_name + suffix, tc.ownership_type_name_for_var(owned_name), assign_id)
		marked = true
	}
	if !marked {
		st.owned_vars.delete(lhs_name)
		st.owned_var_types.delete(lhs_name)
	}
	borrow_snapshots := tc.ownership_borrower_snapshot(temp_name)
	tc.ownership_release_borrower(temp_name)
	for snap in borrow_snapshots {
		borrower := snap.borrow.borrower
		target_borrower := if ownership_storage_key_is_descendant(borrower, temp_name) {
			lhs_name + borrower[temp_name.len..]
		} else {
			lhs_name
		}
		tc.ownership_add_borrow(snap.var_name, target_borrower, snap.borrow.pos, snap.borrow.is_mut)
	}
}

// A map with value type T stores a copy of the pointee for m[key] = &value.
// Keep the loan if a shallow copy can still share storage with the source.
fn (tc &TypeChecker) ownership_map_copies_pointee(lhs_id flat.NodeId, rhs_id flat.NodeId) bool {
	lhs := tc.a.node(lhs_id)
	if lhs.kind != .index || lhs.children_count < 2 {
		return false
	}
	base := tc.resolve_type(tc.a.child(lhs, 0))
	map_type := map_type_from_receiver(unwrap_pointer(base)) or { return false }
	value := unalias_type(map_type.value_type)
	rhs_type := tc.resolve_type(rhs_id)
	rhs := unalias_type(rhs_type)
	if rhs !is Pointer || !semantic_types_equal(value, unalias_type(unwrap_pointer(rhs)))
		|| tc.ownership_type_requires_destruction(value) || tc.ownership_type_is_owned(value) {
		return false
	}
	mut seen := map[u32]bool{}
	return tc.ownership_copy_has_independent_storage(value, mut seen)
}

fn (mut tc TypeChecker) ownership_assign_to_name(lhs_id flat.NodeId, lhs_name string, rhs_id flat.NodeId, lhs_type Type, assign_id flat.NodeId) {
	if source := tc.ownership_borrowed_alias_source(lhs_name, true) {
		tc.ownership_consume_stored_expr(rhs_id, source, lhs_name, assign_id)
		return
	}
	payload := tc.ownership_sum_constructor_payload(rhs_id) or { rhs_id }
	retains_sum_owner := lhs_name in tc.ownership_state().owned_vars
		&& tc.sum_escape_has_pointer_variant(lhs_type)
		&& unalias_type(tc.resolve_type(payload)) is Pointer
	defer {
		// A same-pointer replacement keeps the runtime owner bit. Retain its
		// conditional move obligation unless a new source supplies a loan.
		if retains_sum_owner && tc.ownership_borrowed_alias_source(lhs_name, false) == none {
			tc.ownership_mark_owned(lhs_name, lhs_type, assign_id)
		}
	}
	rhs_name := tc.ownership_expr_ident_name(tc.ownership_sum_wrapped_value(rhs_id, lhs_type))
	if lhs_name == rhs_name && unalias_type(lhs_type) is Pointer {
		return
	}
	if lhs_name != rhs_name || !tc.sum_escape_has_pointer_variant(lhs_type) {
		tc.ownership_release_borrower(lhs_name)
	}
	mut st := tc.ownership_state()
	st.moved_vars.delete(lhs_name)
	tc.ownership_drop_pending_branch_moves(lhs_name)
	if lhs_name != rhs_name {
		tc.ownership_clear_descendant_state(lhs_name)
	}
	if tc.ownership_reject_sum_aggregate_store(lhs_name, rhs_id, lhs_type, assign_id) { return }
	if tc.ownership_transfer_inner_sum_local(lhs_name, rhs_id, lhs_type, assign_id) { return }
	if tc.ownership_mark_sum_borrow(lhs_name, rhs_id, lhs_type, assign_id) { return }
	if tc.ownership_expr_is_borrow(rhs_id) {
		if tc.ownership_sum_value_creates_owner(rhs_id, lhs_type) {
			tc.ownership_mark_owned(lhs_name, lhs_type, assign_id)
			return
		}
		st.owned_vars.delete(lhs_name)
		st.owned_var_types.delete(lhs_name)
		name := tc.ownership_borrowed_name(rhs_id)
		if name.len > 0 {
			tc.ownership_add_borrow(name, lhs_name, assign_id, false)
			if tc.ownership_map_copies_pointee(lhs_id, rhs_id) {
				tc.ownership_release_borrow(name, lhs_name)
			}
		}
		return
	}
	pointer_projection := rhs_name.contains_any('.[') && unalias_type(lhs_type) is Pointer
		&& !lhs_name.contains_any('.[') && tc.name_has_local_binding(lhs_name)
		&& !tc.ident_is_global_binding(lhs_name) && unalias_type(tc.resolve_type(rhs_id)) is Pointer
	if tc.ownership_clone_field_of_dropped_local(rhs_id, tc.ownership_unwrap_expr(rhs_id),
		rhs_name)
	{
		tc.ownership_mark_owned(lhs_name, tc.resolve_type(rhs_id), assign_id)
		return
	}
	// A local set from a smartcast of a view binding shares the container's box too.
	if !lhs_name.contains_any('.[') && tc.ownership_inherit_smartcast_view(lhs_name, rhs_id) {
		return
	}
	// A by-value copy of a `for mut` binding is cloned below, so it shares no loan.
	copies_loop_binding := unalias_type(lhs_type) !is Pointer
		&& tc.ownership_name_is_mut_loop_binding(rhs_name)
	// A view binding stored into a field or an element would give that storage a
	// second reference to the box its container still drops: copy or reject it below.
	stores_view_binding := lhs_name.contains_any('.[')
		&& tc.ownership_expr_is_shared_view_binding(rhs_id)
	if !copies_loop_binding && !stores_view_binding
		&& tc.ownership_alias_storage(lhs_name, rhs_name, assign_id, pointer_projection) {
		return
	}
	if tc.ownership_mark_borrow_from_call_return(lhs_name, rhs_id, assign_id) {
		return
	}
	if tc.ownership_method_value_clones_receiver(rhs_id) {
		st.owned_vars.delete(lhs_name)
		st.owned_var_types.delete(lhs_name)
		return
	}
	// Autofree keeps V1's aliasing semantics for an element read from a by-value
	// parameter, as for a guard binding (`if val := t[k]`): the caller keeps owning the
	// element, so the local neither moves it out of the container nor drops it.
	if tc.autofree_mode && lhs_name != rhs_name && !lhs_name.contains_any('.[')
		&& tc.ownership_expr_is_value_param_element(rhs_id) {
		st.owned_vars.delete(lhs_name)
		st.owned_var_types.delete(lhs_name)
		return
	}
	if !lhs_name.contains_any('.[') && tc.name_has_local_binding(lhs_name)
		&& tc.ownership_shares_own_clone_receiver(rhs_id, lhs_type) {
		st.owned_vars.delete(lhs_name)
		st.owned_var_types.delete(lhs_name)
		return
	}
	// A by-value parameter still belongs to the caller under autofree. Copy its
	// struct fields before registering an independent destructor for the local.
	if tc.autofree_mode && unalias_type(lhs_type) is Struct && !lhs_name.contains_any('.[') {
		clean_id := tc.ownership_unwrap_expr(rhs_id)
		if tc.valid_node_id(clean_id) && tc.a.node(clean_id).kind == .selector
			&& tc.ownership_expr_projects_value_param(clean_id)
			&& tc.ownership_type_requires_destruction(lhs_type)
			&& !tc.ownership_cur_fn_is_manualfree() && tc.ownership_custom_drops_have_clone(lhs_type) {
			st.borrowed_projection_actions[int(rhs_id)] = .clone_value
			st.borrowed_projection_actions[int(clean_id)] = .clone_value
			tc.ownership_mark_owned(lhs_name, lhs_type, assign_id)
			return
		}
	}
	// A pointer-backed indexed alias is cloned before it overwrites possibly overlapping
	// storage. Keep the source owned and record the independent replacement owner.
	if tc.ownership_expr_clones_borrowed_storage(rhs_id) {
		tc.ownership_mark_owned(lhs_name, lhs_type, assign_id)
		return
	}
	// A field of a by-value parameter that is stored in a field (or a global) is
	// copied too: the caller still owns and frees the parameter.
	if lhs_name != rhs_name && tc.ownership_clone_value_param_field_store(lhs_name, rhs_id) {
		tc.ownership_mark_owned(lhs_name, lhs_type, assign_id)
		return
	}
	// A global outlives the call, so like a field it needs its own copy of a parameter.
	if lhs_name != rhs_name && (tc.ownership_clone_autofree_aggregate_alias(rhs_id, lhs_type,
		lhs_name.contains_any('.[') || (tc.autofree_mode
			&& tc.ownership_autofree_name_outlives_fn(lhs_name)))
		|| tc.ownership_clone_autofree_outer_scope_string(lhs_name, rhs_id, lhs_type)) {
		tc.ownership_mark_owned(lhs_name, lhs_type, assign_id)
		return
	}
	if lhs_name != rhs_name && tc.ownership_clone_autofree_inner_move(rhs_id, rhs_name) {
		tc.ownership_mark_owned(lhs_name, tc.ownership_type_for_var(rhs_name, lhs_type), assign_id)
		return
	}
	// `mut local := *dst` on a `mut` parameter is a mutable access to the caller's
	// variable, not a read of retained storage to copy. Inside `unsafe` the
	// dereference keeps V's shallow array-header semantics, so writes through the
	// local reach the caller's array, and the local stays a non-owning alias.
	if tc.unsafe_depth > 0 {
		if param := tc.ownership_mut_param_deref_source(rhs_id) {
			if param != lhs_name {
				st.owned_vars.delete(lhs_name)
				st.owned_var_types.delete(lhs_name)
				st.moved_vars.delete(lhs_name)
				tc.ownership_add_borrow(param, lhs_name, assign_id, true)
			}
			return
		}
	}
	// A read from retained storage either becomes an independent clone or is rejected.
	// Never let an uncloneable borrowed read fall through to move bookkeeping.
	match tc.ownership_borrowed_projection_action(rhs_id, assign_id) {
		.string_view {
			tc.ownership_mark_string_view(lhs_name, rhs_id, assign_id)
			return
		}
		.clone_value, .owned_value {
			// The drop uses the storage's type: a Cat stored into an Animal owns
			// the wrapper, not a bare Cat field layout.
			storage_type := if unalias_type(lhs_type) is SumType {
				lhs_type
			} else {
				tc.ownership_projection_value_type(rhs_id)
			}
			tc.ownership_mark_owned(lhs_name, storage_type, assign_id)
			return
		}
		.reject_copy {
			// The diagnostic rejects this assignment. Keep the shallow recovery value
			// non-owning so error recovery cannot destroy storage retained by the source.
			st.owned_vars.delete(lhs_name)
			st.owned_var_types.delete(lhs_name)
			return
		}
		.not_borrowed {}
	}
	tc.ownership_update_array_length(lhs_name, rhs_id)
	tc.ownership_mark_struct_literal_fields(lhs_name, rhs_id, assign_id)
	array_literal_owned := tc.ownership_mark_array_literal_elements(lhs_name, rhs_id, assign_id)
	array_init_owned := tc.ownership_mark_array_init_elements(lhs_name, rhs_id, assign_id)
	map_literal_owned := tc.ownership_mark_map_literal_entries(lhs_name, rhs_id, assign_id)
	rhs_node := tc.a.nodes[int(tc.ownership_unwrap_expr(rhs_id))]
	aggregate_literal_owned :=
		rhs_node.kind in [.array_literal, .array_init, .map_init, .struct_init, .assoc]
			&& tc.ownership_type_requires_destruction(lhs_type)
	if array_literal_owned || array_init_owned || map_literal_owned || aggregate_literal_owned {
		storage_type := if unalias_type(lhs_type) is SumType {
			lhs_type
		} else {
			tc.resolve_type(rhs_id)
		}
		tc.ownership_mark_owned(lhs_name, storage_type, assign_id)
		return
	}
	if tc.ownership_mark_from_conditional_expr(lhs_name, rhs_id, lhs_type, assign_id) {
		return
	}
	// `e := Sum(x)` copies `x` into the sum value, as `e := x` does.
	if tc.autofree_mode {
		if sum_payload := tc.ownership_sum_constructor_payload(rhs_id) {
			payload_name := tc.ownership_expr_ident_name(sum_payload)
			if payload_name.len > 0 && tc.ownership_mark_autofree_local_copy(lhs_name, payload_name,
				sum_payload, lhs_type, assign_id) {
				// The sum constructor is lowered from the cast, which takes the copy.
				mut sum_st := tc.ownership_state()
				sum_st.borrowed_projection_actions[int(rhs_id)] = .clone_value
				sum_st.borrowed_projection_actions[int(tc.ownership_unwrap_expr(rhs_id))] = .clone_value
				tc.ownership_mark_owned(lhs_name, lhs_type, assign_id)
				return
			}
		}
	}
	if tc.ownership_sum_value_creates_owner(rhs_id, lhs_type) {
		// An update wrapped in a sum also moves (or copies) the inherited fields of
		// its base, as an update that is not wrapped does.
		if tc.autofree_mode && tc.valid_node_id(payload) && tc.a.node(payload).kind == .assoc {
			tc.ownership_mark_assoc_literal_fields_with_mode(lhs_name, payload, assign_id, true)
		}
		tc.ownership_mark_owned(lhs_name, lhs_type, assign_id)
		return
	}
	if tc.ownership_mark_from_call(lhs_name, rhs_id, assign_id) {
		// A specialized generic call can still resolve here as `Container[T]`.
		// Preserve the checked concrete assignment type for the eventual Drop call.
		if tc.ownership_type_is_owned(lhs_type)
			|| (unalias_type(lhs_type) is SumType && lhs_name in st.owned_vars) {
			tc.ownership_mark_owned(lhs_name, lhs_type, assign_id)
		}
		return
	}
	// An interpolation (or concatenation) always builds a new string when it
	// allocates; a local holding it owns that buffer and drops it at scope end.
	// A literal is safe to return as a fresh value, but its static storage
	// needs no cleanup. rhs_node already looks through parentheses.
	if tc.autofree_mode && rhs_node.kind != .string_literal && tc.a.node(lhs_id).kind == .ident
		&& unalias_type(lhs_type) is String && (tc.ownership_expr_is_fresh_string(rhs_id)
		|| tc.ownership_owns_option_string_call(rhs_id, tc.a.node(lhs_id).value)) {
		tc.ownership_mark_owned(lhs_name, lhs_type, assign_id)
		return
	}
	lhs_owned := tc.ownership_type_is_owned(lhs_type)
	if rhs_name.len > 0 {
		if returned_value_is_scalar_copy(lhs_type) {
			// A read of a scalar copies its value even when the source is borrowed.
			st.owned_vars.delete(lhs_name)
			st.owned_var_types.delete(lhs_name)
			return
		}
		tc.ownership_reject_global_move(rhs_name, assign_id, lhs_name, false)
		if tc.autofree_mode && tc.ownership_mark_autofree_local_copy(lhs_name, rhs_name, rhs_id,
			lhs_type, assign_id)
		{
			return
		}
		if tc.autofree_mode && tc.ownership_mark_autofree_moved_copy(lhs_name, rhs_name, rhs_id, assign_id) {
			return
		}
		// The real target of a multiple assignment is `lhs_id`; `lhs_name` is a temporary.
		store_name := tc.ownership_lhs_name(lhs_id)
		if (store_name.contains_any('.[') || tc.ident_is_global_binding(store_name))
			&& tc.ownership_store_clones_moved_local(lhs_name, rhs_id, rhs_name, assign_id) {
			return
		}
		if rhs_name in st.owned_vars {
			if tc.ownership_clone_autofree_owned_field_read(rhs_id, rhs_name, lhs_type) {
				tc.ownership_mark_owned(lhs_name, lhs_type, assign_id)
				return
			}
			descendants := tc.ownership_owned_descendant_names(rhs_name)
			source_type := tc.ownership_type_for_var(rhs_name, lhs_type)
			if tc.ownership_move_var_result(rhs_name, lhs_name, assign_id, false, '', true) {
				target_type := if unalias_type(lhs_type) is SumType
					|| unalias_type(lhs_type) is Interface {
					lhs_type
				} else {
					source_type
				}
				tc.ownership_mark_owned(lhs_name, target_type, assign_id)
				if rhs_name != lhs_name && tc.sum_escape_has_pointer_variant(target_type) {
					tc.ownership_release_borrower(rhs_name)
				}
				for source_name in descendants {
					suffix := source_name[rhs_name.len..]
					tc.ownership_mark_owned_name(lhs_name + suffix, tc.ownership_type_name_for_var(source_name), assign_id)
					st.owned_vars.delete(source_name)
					st.owned_var_types.delete(source_name)
					st.moved_vars.delete(source_name)
				}
			}
			return
		}
		moved_descendants := tc.ownership_transfer_owned_descendants(rhs_name, lhs_name, assign_id)
		moved_types := tc.ownership_move_overlapping_dynamic_storage(rhs_name, lhs_name, assign_id, false, '', true)
		if tc.autofree_mode && rhs_node.kind == .index && rhs_node.value != 'range'
			&& !tc.ownership_type_requires_drop(tc.resolve_type(rhs_id))
			&& (moved_descendants || moved_types.len > 0) {
			// A whole indexed aggregate transfers its field owners. Clear only that
			// exact source slot and retain the aggregate's type for the new owner.
			tc.ownership_mark_index_move_read(rhs_name, assign_id)
			tc.ownership_mark_owned(lhs_name, tc.resolve_type(rhs_id), assign_id)
			return
		}
		if moved_types.len > 0 {
			tc.ownership_mark_owned_name(lhs_name, moved_types[0], assign_id)
			return
		}
		rhs_type := tc.resolve_type(rhs_id)
		if tc.ownership_expr_is_mutable_index_move(rhs_id, rhs_type) {
			tc.ownership_mark_index_move_read(rhs_name, assign_id)
			tc.ownership_mark_owned(lhs_name, rhs_type, assign_id)
			return
		}
		rhs_owned := tc.ownership_type_is_owned(rhs_type)
		if rhs_owned || lhs_owned {
			source_type := if rhs_owned { rhs_type } else { lhs_type }
			tc.ownership_mark_owned(rhs_name, source_type, assign_id)
			tc.ownership_move_var(rhs_name, lhs_name, assign_id, false, '', true)
			tc.ownership_mark_owned(lhs_name, tc.ownership_type_for_var(rhs_name, source_type), assign_id)
			return
		}
	}
	if lhs_owned || tc.ownership_type_is_owned(tc.resolve_type(rhs_id)) {
		tc.ownership_mark_owned(lhs_name, lhs_type, assign_id)
		return
	}
	if lhs_name != rhs_name {
		st.owned_vars.delete(lhs_name)
		st.owned_var_types.delete(lhs_name)
	}
}

// ownership_mark_autofree_local_copy makes `a := b` (or `a = b`) copy `b` under
// -autofree. Autofree keeps V1's aliasing semantics, so `b` stays usable after
// the copy (see ownership_report_moved), and `b` may be a parameter or another
// value that `a` must not own. Sharing the storage would let a drop of `a` (for
// example when `a` is reassigned) free the value that `b` still uses.
fn (mut tc TypeChecker) ownership_mark_autofree_local_copy(lhs_name string, rhs_name string, rhs_id flat.NodeId, lhs_type Type, assign_id flat.NodeId) bool {
	// Only a copy into another local: a store into a field, element or map value still
	// moves the local into its container, which then frees it.
	// A `@[manualfree]` body releases its values itself, so a copy would leave an owner
	// that nothing frees.
	if tc.ownership_cur_fn_is_manualfree() || lhs_name == rhs_name || rhs_name.contains('[')
		|| lhs_name.contains_any('.[') || !tc.name_has_local_binding(lhs_name)
		|| tc.ident_is_global_binding(lhs_name) {
		return false
	}
	clean_id := tc.ownership_unwrap_expr(rhs_id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	// An immutable alias of an immutable owned local in the same scope can't be
	// reassigned and dies with its source, so it still takes the value over: one free.
	if tc.a.nodes[int(clean_id)].kind == .ident && rhs_name in tc.ownership_state().owned_vars
		&& !tc.ident_is_mutable_lvalue(lhs_name) && !tc.ident_is_mutable_lvalue(rhs_name) {
		frame := tc.ownership_decl_frame_index(lhs_name)
		if frame >= 0 && frame == tc.ownership_decl_frame_index(rhs_name) {
			return false
		}
	}
	// A field of a local (`a := b.f`) is copied too: `b.f` stays usable, and `b` still
	// frees it.
	clean_kind := tc.a.nodes[int(clean_id)].kind
	if clean_kind != .ident && (clean_kind != .selector || !rhs_name.contains('.')
		|| !tc.name_has_local_binding(rhs_name.all_before('.'))
		|| tc.ident_is_global_binding(rhs_name.all_before('.'))) {
		return false
	}
	typ := tc.resolve_type(clean_id)
	if !tc.ownership_type_requires_destruction(typ) {
		return false
	}
	// A sum with a pointer variant, even nested in the value, carries an explicit
	// runtime owner, so a copy of an owned local moves that owner and keeps the pointer's
	// identity. A parameter (or a local the checker doesn't own) has no owner to move here,
	// so it is copied.
	mut seen := map[u32]bool{}
	if rhs_name.all_before('.') in tc.ownership_state().owned_vars
		&& tc.ownership_owned_storage_contains_pointer_sum(typ, 0, mut seen) {
		return false
	}
	if _ := tc.ownership_borrowed_copy_missing_clone(clean_id, typ) {
		return false
	}
	// A type with its own `free()` that may hold a resource handle is only cloned with
	// its own `clone()`. Without one the value keeps moving, so only one of them frees it.
	mut clone_seen := map[u64]bool{}
	if _ := tc.ownership_default_clone_missing_method_inner(typ, false, mut clone_seen) {
		return false
	}
	seen.clear()
	if tc.ownership_type_has_handle_drop(typ, mut seen) {
		return false
	}
	mut st := tc.ownership_state()
	st.borrowed_projection_actions[int(rhs_id)] = .clone_value
	st.borrowed_projection_actions[int(clean_id)] = .clone_value
	// `a = b` where `a` is an option (`?T`) wraps the copy, so `a` is dropped as the option.
	owned_type := if unalias_type(lhs_type) is OptionType { lhs_type } else { typ }
	tc.ownership_mark_owned(lhs_name, owned_type, assign_id)
	return true
}

// ownership_mark_autofree_moved_copy makes `h.s = x` or `m[k] = x` store a copy when an earlier
// statement already moved the local `x`, as `values << x` does. The storage that took the value
// still owns and frees it, so a second store must not share it.
fn (mut tc TypeChecker) ownership_mark_autofree_moved_copy(lhs_name string, rhs_name string, rhs_id flat.NodeId, assign_id flat.NodeId) bool {
	st := tc.ownership_state()
	if lhs_name == rhs_name || rhs_name in st.owned_vars || rhs_name !in st.moved_vars {
		return false
	}
	return tc.ownership_mark_autofree_field_copy(lhs_name, rhs_id, tc.ownership_unwrap_expr(rhs_id),
		assign_id, false)
}

// ownership_map_fallback_index identifies an unsafe map pointer lookup whose local
// borrows a hit but owns the default constructed on a miss. Zero means no guard.
pub fn (tc &TypeChecker) ownership_map_fallback_index(id flat.NodeId) int {
	if !tc.autofree_mode || isnil(tc.ownership) { return 0 }
	return tc.ownership.map_fallbacks[int(id)]
}

fn (tc &TypeChecker) unsafe_map_pointer_lookup(id flat.NodeId) int {
	decl := tc.a.node(id)
	if decl.kind !in [.decl_assign, .assign] || decl.children_count != 2 { return 0 }
	clean := tc.ownership_unwrap_expr(tc.a.child(decl, 1))
	if !tc.valid_node_id(clean) || tc.a.node(clean).kind != .block { return 0 }
	index := tc.ownership_unwrap_unsafe_value(clean)
	if index == clean || !tc.ownership_guard_source_is_map_lookup(index)
		|| unalias_type(tc.resolve_type(tc.a.child(tc.a.node(index), 0))) !is Pointer {
		return 0
	}
	return int(index)
}

// ownership_expr_is_value_param_element reports whether `id` directly indexes an element
// held by a visible by-value parameter (`values[key]`).
fn (tc &TypeChecker) ownership_expr_is_value_param_element(id flat.NodeId) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.nodes[int(clean_id)]
	return node.kind == .index && node.value != 'range' && node.children_count > 0
		&& tc.ownership_expr_projects_value_param(clean_id)
}

fn (tc &TypeChecker) ownership_expr_is_mutable_index_move(id flat.NodeId, typ Type) bool {
	if !tc.valid_node_id(id) || !tc.ownership_type_requires_destruction(typ)
		|| !tc.expr_root_is_mutable_lvalue(id) || !tc.ownership_expr_ident_name(id).contains('.') {
		return false
	}
	mut source_id := id
	for tc.valid_node_id(source_id) {
		node := tc.a.nodes[int(source_id)]
		if node.kind in [.paren, .expr_stmt, .cast_expr] && node.children_count > 0 {
			source_id = tc.a.child(&node, 0)
			continue
		}
		return node.kind == .index && node.value != 'range'
	}
	return false
}

fn (mut tc TypeChecker) ownership_assign_shadowing_same_name(lhs_name string, rhs_id flat.NodeId, lhs_type Type, assign_id flat.NodeId) bool {
	rhs_name := tc.ownership_expr_ident_name(rhs_id)
	if lhs_name == '' || lhs_name != rhs_name {
		return false
	}
	mut st := tc.ownership_state()
	tc.ownership_reject_global_move(rhs_name, assign_id, lhs_name, false)
	if rhs_name in st.owned_vars {
		source_type := tc.ownership_type_for_var(rhs_name, lhs_type)
		if tc.ownership_move_var_result(rhs_name, lhs_name, assign_id, false, '', true) {
			tc.ownership_refresh_scope_snapshot(lhs_name)
			tc.ownership_mark_owned(lhs_name, source_type, assign_id)
		}
		return true
	}
	mut moved_descendants := map[string]u32{}
	for source_name in tc.ownership_owned_descendant_names(rhs_name) {
		type_name := tc.ownership_type_name_for_var(source_name)
		if tc.ownership_move_var_result(source_name, lhs_name, assign_id, false, '', true) {
			moved_descendants[source_name] = type_name
		}
	}
	if moved_descendants.len > 0 {
		tc.ownership_refresh_scope_snapshot(lhs_name)
		for source_name, type_name in moved_descendants {
			tc.ownership_mark_owned_name(source_name, type_name, assign_id)
		}
		return true
	}
	rhs_type := tc.resolve_type(rhs_id)
	rhs_owned := tc.ownership_type_is_owned(rhs_type)
	lhs_owned := tc.ownership_type_is_owned(lhs_type)
	if rhs_owned || lhs_owned {
		source_type := if rhs_owned { rhs_type } else { lhs_type }
		tc.ownership_mark_owned(rhs_name, source_type, assign_id)
		if tc.ownership_move_var_result(rhs_name, lhs_name, assign_id, false, '', true) {
			tc.ownership_refresh_scope_snapshot(lhs_name)
			tc.ownership_mark_owned(lhs_name, source_type, assign_id)
		}
		return true
	}
	return false
}

fn (mut tc TypeChecker) ownership_track_fn_value_binding(lhs_name string, rhs_id flat.NodeId) {
	if lhs_name == '' || lhs_name == '_' {
		return
	}
	mut st := tc.ownership_state()
	if fn_name := tc.ownership_fn_value_name_from_expr(rhs_id) {
		st.ownership_fn_value_vars[lhs_name] = fn_name
		return
	}
	if fn_name := tc.ownership_fn_return_fn_value_from_call(rhs_id) {
		st.ownership_fn_value_vars[lhs_name] = fn_name
		return
	}
	st.ownership_fn_value_vars.delete(lhs_name)
}

fn (mut tc TypeChecker) ownership_note_fn_return_fn_value(fn_name string, value_name string) {
	if fn_name == '' || value_name == '' {
		return
	}
	mut st := tc.ownership_state()
	st.own_summaries()
	if existing := st.ownership_fn_return_fn_values[fn_name] {
		if existing.len == 0 || existing == value_name {
			return
		}
		st.ownership_fn_return_fn_values[fn_name] = ''
		st.log_summary_list_key(ownership_summary_fn_return_fn_values, fn_name)
		return
	}
	st.ownership_fn_return_fn_values[fn_name] = value_name
	st.log_summary_list_key(ownership_summary_fn_return_fn_values, fn_name)
}

fn (mut tc TypeChecker) ownership_fn_return_fn_value_from_call(id flat.NodeId) ?string {
	call_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(call_id) {
		return none
	}
	node := tc.a.nodes[int(call_id)]
	if node.kind != .call {
		return none
	}
	call_name := tc.ownership_call_name(call_id)
	if call_name.len == 0 {
		return none
	}
	tc.ownership_record_return_dependency(call_name)
	fn_value := tc.ownership_state().ownership_fn_return_fn_values[call_name] or { return none }
	if fn_value.len == 0 {
		return none
	}
	return fn_value
}

fn (mut tc TypeChecker) ownership_fn_value_name_from_expr(id flat.NodeId) ?string {
	if name := tc.resolved_fn_value_name(id) {
		return name
	}
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return none
	}
	node := tc.a.nodes[int(clean_id)]
	match node.kind {
		.fn_literal {
			fn_name := ownership_fn_literal_name(tc.ownership_state().cur_fn, clean_id)
			tc.ownership_register_fn_literal_signature(fn_name, node)
			return fn_name
		}
		.ident {
			if mapped := tc.ownership_state().ownership_fn_value_vars[node.value] {
				return mapped
			}
		}
		.cast_expr {
			if node.children_count > 0 {
				return tc.ownership_fn_value_name_from_expr(tc.a.child(&node, 0))
			}
		}
		else {}
	}

	if tc.fn_value_shadowed_by_value(node) {
		return none
	}
	return tc.fn_value_key(node)
}

fn (mut tc TypeChecker) ownership_fn_literal_call_info(fn_name string) ?CallInfo {
	if tc.ownership == unsafe { nil } {
		return none
	}
	ret_type := tc.ownership.ownership_fn_literal_ret_types[fn_name] or { return none }
	params := tc.ownership.ownership_fn_literal_param_types[fn_name] or { []Type{} }
	return CallInfo{
		name:         fn_name
		params:       params.clone()
		return_type:  ret_type
		params_known: true
	}
}

fn (mut tc TypeChecker) ownership_register_fn_literal_signature(fn_name string, node flat.Node) {
	if fn_name == '' || fn_name in tc.fn_ret_types {
		return
	}
	mut params := []Type{}
	mut shared_params := []bool{}
	for i in 0 .. node.children_count {
		child := tc.a.child_node(&node, i)
		if child.kind == .param {
			params << tc.parse_type(child.typ)
			shared_params << param_source_type_is_shared(child.typ)
		}
	}
	ret_type := tc.parse_type(node.typ)
	if !tc.parallel_check_sparse {
		tc.register_fn_signature(fn_name, ret_type, params, shared_params, false, false)
		if tc.ownership_return_record_calls || tc.ownership_param_track_changes {
			// A formerly unresolved call can now bind to the new literal signature.
			tc.selected_file_resolve_context_changed()
		}
	} else {
		mut st := tc.ownership_state()
		if fn_name in st.ownership_fn_literal_ret_types {
			return
		}
		st.ownership_fn_literal_ret_types[fn_name] = ret_type
		st.ownership_fn_literal_param_types[fn_name] = params.clone()
	}
	tc.ownership_register_fn_param_mut(fn_name, tc.ownership_node_param_mut_flags(node))
}

// ownership_consume_array_literal_element moves an element into an array literal. Autofree
// keeps V1's aliasing semantics (see ownership_report_moved), where `[a, b]` leaves `a` and
// `b` usable, so an owned local is cloned into the literal instead of being moved: each
// then frees its own copy.
fn (mut tc TypeChecker) ownership_consume_array_literal_element(elem_id flat.NodeId) {
	if tc.autofree_mode && tc.ownership_mark_array_literal_local_clone(elem_id) {
		return
	}
	tc.ownership_consume_expr(elem_id, 'array element', elem_id)
}

fn (mut tc TypeChecker) ownership_mark_array_literal_local_clone(elem_id flat.NodeId) bool {
	clean_id := tc.ownership_unwrap_expr(elem_id)
	if !tc.valid_node_id(clean_id) || tc.a.nodes[int(clean_id)].kind != .ident {
		return false
	}
	mut st := tc.ownership_state()
	if tc.ownership_expr_ident_name(clean_id) !in st.owned_vars {
		return false
	}
	typ := tc.resolve_type(clean_id)
	if !tc.ownership_type_requires_destruction(typ) {
		return false
	}
	if _ := tc.ownership_borrowed_copy_missing_clone(clean_id, typ) {
		return false
	}
	// A resource without its own clone stays moved into the literal, which then has its
	// only owner.
	mut seen := map[u64]bool{}
	if _ := tc.ownership_default_clone_missing_method_inner(typ, true, mut seen) {
		return false
	}
	st.borrowed_projection_actions[int(elem_id)] = .clone_value
	st.borrowed_projection_actions[int(clean_id)] = .clone_value
	return true
}

fn (mut tc TypeChecker) ownership_consume_array_init_expr(node flat.Node) {
	if node.kind != .array_init {
		return
	}
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		child := tc.a.nodes[int(child_id)]
		if child.kind == .field_init {
			if child.value == 'init' && child.children_count > 0 {
				init_id := tc.a.child(&child, 0)
				tc.ownership_consume_expr(init_id, 'array element', init_id)
			}
			continue
		}
		tc.ownership_consume_expr(child_id, 'array element', child_id)
	}
}

fn (mut tc TypeChecker) ownership_update_array_length(lhs_name string, rhs_id flat.NodeId) {
	if lhs_name == '' {
		return
	}
	mut st := tc.ownership_state()
	id := tc.ownership_unwrap_expr(rhs_id)
	if tc.valid_node_id(id) {
		node := tc.a.nodes[int(id)]
		if node.kind == .array_literal {
			st.array_lengths[lhs_name] = node.children_count
			return
		}
		if node.kind == .array_init {
			length := tc.ownership_array_init_length(node) or {
				st.array_lengths.delete(lhs_name)
				return
			}
			st.array_lengths[lhs_name] = length
			return
		}
	}
	rhs_name := tc.ownership_expr_ident_name(rhs_id)
	if rhs_name.len > 0 {
		if length := st.array_lengths[rhs_name] {
			st.array_lengths[lhs_name] = length
			return
		}
	}
	if lhs_name != rhs_name {
		st.array_lengths.delete(lhs_name)
	}
}

fn (tc &TypeChecker) ownership_array_init_length(node flat.Node) ?int {
	mut element_count := 0
	for i in 0 .. node.children_count {
		child := tc.a.child_node(&node, i)
		if child.kind != .field_init {
			element_count++
			continue
		}
		if child.value != 'len' {
			continue
		}
		if child.children_count == 0 {
			return none
		}
		len_id := tc.a.child(child, 0)
		if !tc.valid_node_id(len_id) {
			return none
		}
		len_node := tc.a.nodes[int(len_id)]
		if len_node.kind != .int_literal || !len_node.value.is_int() {
			return none
		}
		return len_node.value.int()
	}
	return element_count
}

fn (mut tc TypeChecker) ownership_transfer_owned_descendants(source_prefix string, target_prefix string, pos flat.NodeId) bool {
	if source_prefix == '' || target_prefix == '' || source_prefix == target_prefix {
		return false
	}
	mut moved_any := false
	for source_name in tc.ownership_owned_descendant_names(source_prefix) {
		suffix := source_name[source_prefix.len..]
		target_name := target_prefix + suffix
		type_name := tc.ownership_type_name_for_var(source_name)
		if tc.ownership_move_var_result(source_name, target_name, pos, false, '', true) {
			tc.ownership_mark_owned_name(target_name, type_name, pos)
			moved_any = true
		}
	}
	return moved_any
}

fn (mut tc TypeChecker) ownership_move_owned_descendants(source_prefix string, target string, pos flat.NodeId, is_fn_call bool, fn_name string, suggest_clone bool) bool {
	if source_prefix == '' {
		return false
	}
	mut moved_any := false
	for source_name in tc.ownership_owned_descendant_names(source_prefix) {
		if tc.ownership_move_var_result(source_name, target, pos, is_fn_call, fn_name, suggest_clone) {
			moved_any = true
		}
	}
	return moved_any
}

fn (mut tc TypeChecker) ownership_transfer_owned_descendants_to_param(source_prefix string, fn_name string, param_idx int, pos flat.NodeId) bool {
	return tc.ownership_transfer_owned_descendants_to_param_with_suffix(source_prefix, fn_name, param_idx, '', pos)
}

fn (mut tc TypeChecker) ownership_transfer_owned_descendants_to_param_with_suffix(source_prefix string, fn_name string, param_idx int, target_suffix string, pos flat.NodeId) bool {
	if source_prefix == '' || fn_name == '' || param_idx < 0 {
		return false
	}
	mut moved_any := false
	for source_name in tc.ownership_owned_descendant_names(source_prefix) {
		suffix := source_name[source_prefix.len..]
		type_name := tc.ownership_type_name_for_var(source_name)
		if tc.ownership_move_var_result(source_name, fn_name, pos, true, fn_name, true) {
			tc.ownership_add_fn_param_descendant(fn_name, param_idx, target_suffix + suffix, type_name)
			moved_any = true
		}
	}
	return moved_any
}

// ownership_forget_descendants removes the tracked fields and elements of `name`, so that a
// move of `name` transfers the whole value, also after one of its fields was moved.
fn (mut tc TypeChecker) ownership_forget_descendants(name string) {
	mut st := tc.ownership_state()
	mut descendants := []string{}
	for owned_name, _ in st.owned_vars {
		if ownership_storage_key_is_descendant(owned_name, name) { descendants << owned_name }
	}
	for moved_name, _ in st.moved_vars {
		if ownership_storage_key_is_descendant(moved_name, name) { descendants << moved_name }
	}
	for descendant in descendants {
		st.owned_vars.delete(descendant)
		st.owned_var_types.delete(descendant)
		st.moved_vars.delete(descendant)
	}
}

fn (mut tc TypeChecker) ownership_owned_descendant_names(prefix string) []string {
	if prefix == '' {
		return []string{}
	}
	st := tc.ownership_state()
	mut names := []string{}
	for name, _ in st.owned_vars {
		if ownership_storage_key_is_descendant(name, prefix) {
			names << name
		}
	}
	names.sort()
	mut deduped := []string{cap: names.len}
	for name in names {
		mut covered_by_dynamic := false
		for existing in deduped {
			if ownership_storage_key_has_dynamic_index(existing)
				&& ownership_storage_keys_overlap(name, existing) {
				covered_by_dynamic = true
				break
			}
		}
		if !covered_by_dynamic {
			deduped << name
		}
	}
	return deduped
}

fn (mut tc TypeChecker) ownership_mark_array_literal_elements(lhs_name string, rhs_id flat.NodeId, pos flat.NodeId) bool {
	return tc.ownership_mark_array_literal_elements_with_mode(lhs_name, rhs_id, pos, true)
}

fn (mut tc TypeChecker) ownership_mark_array_literal_elements_with_mode(lhs_name string, rhs_id flat.NodeId, pos flat.NodeId, clear_unowned bool) bool {
	if lhs_name == '' {
		return false
	}
	id := tc.ownership_unwrap_expr(rhs_id)
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind != .array_literal {
		return false
	}
	mut marked := false
	mut st := tc.ownership_state()
	st.array_lengths[lhs_name] = node.children_count
	for i in 0 .. node.children_count {
		elem_id := tc.a.child(&node, i)
		elem := tc.a.nodes[int(elem_id)]
		if elem.kind == .prefix && elem.value == '...' && elem.children_count > 0 {
			spread_type := array_type_from_receiver(tc.resolve_type(tc.a.child(&elem, 0))) or {
				st.array_lengths.delete(lhs_name)
				continue
			}
			if tc.ownership_type_requires_destruction(spread_type.elem_type) {
				marked = true
			}
			st.array_lengths.delete(lhs_name)
			continue
		}
		elem_key := '${lhs_name}[${i}]'
		elem_type := tc.resolve_type(elem_id)
		if tc.ownership_mark_storage_from_expr_with_mode(elem_key, elem_id, elem_type, pos, clear_unowned) {
			marked = true
			continue
		}
		if !clear_unowned {
			continue
		}
		st.owned_vars.delete(elem_key)
		st.owned_var_types.delete(elem_key)
		st.moved_vars.delete(elem_key)
	}
	return marked
}

fn (mut tc TypeChecker) ownership_mark_array_init_elements(lhs_name string, rhs_id flat.NodeId, pos flat.NodeId) bool {
	return tc.ownership_mark_array_init_elements_with_mode(lhs_name, rhs_id, pos, true)
}

fn (mut tc TypeChecker) ownership_mark_array_init_elements_with_mode(lhs_name string, rhs_id flat.NodeId, pos flat.NodeId, clear_unowned bool) bool {
	if lhs_name == '' {
		return false
	}
	id := tc.ownership_unwrap_expr(rhs_id)
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind != .array_init {
		return false
	}
	if length := tc.ownership_array_init_length(node) {
		tc.ownership_state().array_lengths[lhs_name] = length
	}
	mut marked := false
	mut elem_idx := 0
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		child := tc.a.nodes[int(child_id)]
		if child.kind == .field_init {
			if child.value == 'init' && child.children_count > 0 {
				init_id := tc.a.child(&child, 0)
				elem_key := '${lhs_name}[*]'
				elem_type := tc.resolve_type(init_id)
				if tc.ownership_mark_storage_from_expr_with_mode(elem_key, init_id, elem_type, pos, clear_unowned) {
					marked = true
					continue
				}
				if clear_unowned {
					mut st := tc.ownership_state()
					st.owned_vars.delete(elem_key)
					st.owned_var_types.delete(elem_key)
					st.moved_vars.delete(elem_key)
				}
			}
			continue
		}
		elem_key := '${lhs_name}[${elem_idx}]'
		elem_idx++
		elem_type := tc.resolve_type(child_id)
		if tc.ownership_mark_storage_from_expr_with_mode(elem_key, child_id, elem_type, pos, clear_unowned) {
			marked = true
			continue
		}
		if !clear_unowned {
			continue
		}
		mut st := tc.ownership_state()
		st.owned_vars.delete(elem_key)
		st.owned_var_types.delete(elem_key)
		st.moved_vars.delete(elem_key)
	}
	return marked
}

// Autofree still releases an owned local array, with its elements, after `dst << src`
// copies them. Append independent element clones instead of sharing them.
fn (mut tc TypeChecker) ownership_clone_autofree_owned_array_append(elem_id flat.NodeId, rhs_type Type) bool {
	if !tc.autofree_mode || rhs_type !is Array {
		return false
	}
	name := tc.ownership_expr_ident_name(elem_id)
	clean_id := tc.ownership_unwrap_expr(elem_id)
	if name.len == 0 || !tc.valid_node_id(clean_id) {
		return false
	}
	array_type := rhs_type as Array
	if !tc.ownership_type_requires_destruction(array_type.elem_type) {
		return false
	}
	if tc.ownership_expr_is_value_param(clean_id) {
		// The caller still owns and drops the elements of its argument.
		return tc.ownership_clone_autofree_aggregate_alias(elem_id, rhs_type, true)
	}
	if tc.a.node(clean_id).kind == .selector {
		if tc.ownership_expr_projects_value_param(clean_id) {
			if _ := tc.ownership_borrowed_copy_missing_clone(clean_id, rhs_type) {
				return false
			}
			mut st := tc.ownership_state()
			st.borrowed_projection_actions[int(elem_id)] = .clone_value
			st.borrowed_projection_actions[int(clean_id)] = .clone_value
			return true
		}
		// `a << local.field` appends the elements of a field that the local still
		// owns and drops, so the elements are cloned (as for a borrowed read).
		root := name.all_before('.')
		if !name.contains('.') || name.contains('[') || root !in tc.ownership.owned_vars {
			return false
		}
		if _ := tc.ownership_borrowed_copy_missing_clone(clean_id, rhs_type) {
			return false
		}
		mut st := tc.ownership_state()
		st.borrowed_projection_actions[int(elem_id)] = .clone_value
		st.borrowed_projection_actions[int(clean_id)] = .clone_value
		return true
	}
	if tc.a.node(clean_id).kind != .ident {
		return false
	}
	if name !in tc.ownership.owned_vars {
		// The destination frees the elements that it takes, so a local that a later
		// statement reads keeps its own.
		return tc.ownership_moved_local_read_later(clean_id, name)
			&& tc.ownership_autofree_clone_local_read(elem_id)
	}
	return tc.ownership_clone_autofree_aggregate_alias(elem_id, rhs_type, true)
}

// ownership_expr_is_value_param reports whether `id` names a parameter that is passed by
// value and that this function does not own.
fn (tc &TypeChecker) ownership_expr_is_value_param(id flat.NodeId) bool {
	node := tc.a.node(id)
	if node.kind != .ident || node.value in tc.ownership.owned_vars { return false }
	param_owner := tc.fn_context.value_param_owners[node.value] or { return false }
	owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(node.value)) or { return false }
	return voidptr(owner.scope) == voidptr(param_owner.scope) && owner.index == param_owner.index
		&& owner.generation == param_owner.generation
}

fn (mut tc TypeChecker) ownership_mark_array_append_expr(array_id flat.NodeId, elem_id flat.NodeId, pos flat.NodeId) {
	array_name := tc.ownership_expr_ident_name(array_id)
	// `dst << ...src` appends the elements of `src`, so the source analysis
	// below applies to the spread operand, not to the `...` wrapper.
	source_id := tc.ownership_spread_source_id(elem_id)
	if array_name.len == 0 {
		if tc.autofree_mode {
			if rhs_type := tc.ownership_append_many_source_type(array_id, source_id) {
				if tc.ownership_clone_autofree_owned_array_append(source_id, rhs_type) {
					return
				}
			}
		}
		tc.ownership_consume_expr(source_id, 'array append', pos)
		return
	}
	tc.ownership_check_reassign(array_name, pos)
	rhs_type := unwrap_pointer(tc.resolve_type(source_id))
	elem_type := tc.ownership_array_append_elem_type(array_id, elem_id)
	// `[]T << []T` appends many `T` values, while `[][]T << []T` appends one
	// array value. Distinguish those cases before deciding whether to transfer
	// the RHS array itself or its elements.
	if rhs_type is Array && !semantic_types_equal(rhs_type, elem_type) {
		if tc.ownership_clone_autofree_owned_array_append(source_id, rhs_type) {
			return
		}
		tc.ownership_mark_array_append_array(array_name, source_id, pos, elem_id)
		return
	}
	tc.ownership_mark_array_append_element(array_name, array_id, elem_id, pos)
}

// ownership_spread_source_id returns the array operand of a `...src` spread.
fn (tc &TypeChecker) ownership_spread_source_id(id flat.NodeId) flat.NodeId {
	if !tc.valid_node_id(id) {
		return id
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .prefix && node.value == '...' && node.children_count > 0 {
		return tc.a.child(&node, 0)
	}
	return id
}

// ownership_autofree_element_clone makes `a << b[i]`, `a << m[k]`,
// `a.insert(j, b[i])` and `a.prepend(b[i])` store a clone of the element under
// -autofree. Autofree keeps V1's aliasing semantics, so nothing empties `b[i]`
// after the read, and `b` still drops it later (for example in `b.delete(i)` or
// `m.delete(k)`). Sharing the element would leave `a` with freed storage. The
// map read in `m[k] or { default }` is cloned too. It returns the element's type
// when the whole value is a cloned copy that the caller can mark as owned.
fn (mut tc TypeChecker) ownership_autofree_element_clone(raw_id flat.NodeId, elem_id flat.NodeId) ?Type {
	if !tc.autofree_mode {
		return none
	}
	mut clean_id := tc.ownership_unwrap_expr(elem_id)
	if !tc.valid_node_id(clean_id) {
		return none
	}
	// `m[k] or { default }` reads the stored value when the key exists. Clone
	// that read; the default branch keeps its own storage tracking.
	clean_node := tc.a.nodes[int(clean_id)]
	if clean_node.kind == .or_expr && clean_node.children_count > 1
		&& clean_node.value !in ['!', '?'] {
		clean_id = tc.ownership_unwrap_expr(tc.a.child(&clean_node, 0))
		if !tc.valid_node_id(clean_id) {
			return none
		}
	}
	if tc.a.nodes[int(clean_id)].kind != .index {
		return none
	}
	typ := tc.resolve_type(clean_id)
	// A sum with a pointer variant carries an explicit runtime owner, so a copy
	// moves that owner and keeps the pointer's identity.
	if !tc.ownership_type_requires_destruction(typ) || tc.sum_escape_has_pointer_variant(typ) {
		return none
	}
	if _ := tc.ownership_borrowed_copy_missing_clone(clean_id, typ) {
		return none
	}
	mut st := tc.ownership_state()
	st.borrowed_projection_actions[int(clean_id)] = .clone_value
	if clean_node.kind == .or_expr {
		// The default branch may still move a variable; leave that to the
		// regular storage tracking.
		return none
	}
	st.borrowed_projection_actions[int(raw_id)] = .clone_value
	st.borrowed_projection_actions[int(elem_id)] = .clone_value
	return typ
}

// ownership_autofree_clone_insert_value clones an indexed value or a string local
// passed to `array.insert` or `array.prepend`. Autofree skips the rest of the call
// argument bookkeeping (see ownership_after_call).
fn (mut tc TypeChecker) ownership_autofree_clone_insert_value(id flat.NodeId, node flat.Node, info CallInfo) {
	call_name := if info.name.len > 0 { info.name } else { tc.ownership_call_name(id) }
	value_idx := match call_name {
		'array.insert' { 2 }
		'array.prepend' { 1 }
		else { return }
	}
	if node.children_count <= value_idx {
		return
	}
	raw_id := tc.a.child(&node, value_idx)
	value_id := tc.call_arg_value(raw_id)
	if _ := tc.ownership_autofree_element_clone(raw_id, value_id) {
		return
	}
	// The scope that owns a string local still frees it, so the array stores a copy.
	clean_id := tc.ownership_unwrap_expr(value_id)
	if tc.valid_node_id(clean_id) && tc.a.node(clean_id).kind == .ident
		&& unalias_type(tc.resolve_type(clean_id)) is String {
		_ = tc.ownership_autofree_clone_local_read(value_id)
	}
}

// ownership_autofree_detach_spawn_args keeps the by-value arguments and receiver of a spawned
// call alive under -autofree. The thread can outlive the scope that frees them, so it takes
// clones of the locals that it reads. The thread does not free its clones.
fn (mut tc TypeChecker) ownership_autofree_detach_spawn_args(spawn_id flat.NodeId, call_id flat.NodeId, call flat.Node) {
	if tc.ownership_effects_disabled() || tc.ownership_state().library_body_depth > 0
		|| tc.ownership_cur_fn_is_manualfree() || call.children_count == 0 {
		return
	}
	info := tc.resolve_call_info(call_id, call) or { CallInfo{} }
	discarded := tc.direct_parent_kind(spawn_id) in [.expr_stmt, .block, .fn_decl]
	if info.has_receiver && info.params.len > 0 && unalias_type(info.params[0]) !is Pointer
		&& !call_param_is_shared(info, 0) {
		if receiver := tc.ownership_call_receiver_id(call) {
			if !tc.expr_is_shared_arg(receiver) {
				tc.ownership_autofree_detach_spawn_value(receiver, discarded)
			}
		}
	}
	for i in 1 .. call.children_count {
		value_id := tc.call_arg_value(tc.a.child(&call, i))
		arg_id := tc.spread_arg_value(value_id) or { value_id }
		param_idx := i - 1 + int(info.has_receiver)
		if tc.a.node(arg_id).is_mut || tc.expr_is_shared_arg(arg_id)
			|| call_param_is_shared(info, param_idx) || (param_idx < info.params.len
			&& unalias_type(info.params[param_idx]) is Pointer) {
			continue
		}
		tc.ownership_autofree_detach_spawn_value(arg_id, discarded)
	}
}

// ownership_autofree_detach_spawn_value clones the locals that `id` passes to a thread,
// directly, in a literal or as the value of a branch. A local that has no safe clone is moved
// into a thread that nothing waits for, so its scope does not free it.
fn (mut tc TypeChecker) ownership_autofree_detach_spawn_value(id flat.NodeId, discarded bool) {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return
	}
	node := tc.a.nodes[int(clean_id)]
	match node.kind {
		.struct_init, .array_literal, .assoc, .field_init, .cast_expr {
			for i in 0 .. node.children_count {
				tc.ownership_autofree_detach_spawn_value(tc.a.child(&node, i), discarded)
			}
		}
		.if_expr, .match_stmt {
			for i in 1 .. node.children_count {
				tail := tc.branch_tail_expr_id(tc.a.child(&node, i))
				tc.ownership_autofree_detach_spawn_value(tail, discarded)
			}
		}
		.or_expr {
			if node.children_count > 1 && node.value !in ['!', '?'] {
				source := tc.a.child(&node, 0)
				if tc.a.node(tc.ownership_unwrap_expr(source)).kind == .index {
					tc.ownership_autofree_detach_spawn_value(source, discarded)
				}
				tail := tc.branch_tail_expr_id(tc.a.child(&node, 1))
				tc.ownership_autofree_detach_spawn_value(tail, discarded)
			}
		}
		.ident, .selector, .index {
			if !tc.ownership_autofree_clone_local_read(id) && discarded && node.kind == .ident
				&& node.value in tc.ownership_state().owned_vars
				&& tc.ownership_borrow_conflict(node.value, clean_id) == none {
				tc.ownership_move_var(node.value, 'spawned thread', clean_id, false, '', false)
			}
		}
		else {}
	}
}

// ownership_autofree_clone_local_read marks `id`, which reads a local or a value stored in one,
// as a copy that its consumer owns. It returns false when the value holds nothing to free, has no
// safe clone, or is reached through a pointer.
fn (mut tc TypeChecker) ownership_autofree_clone_local_read(id flat.NodeId) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) || tc.ownership_cur_fn_is_manualfree() {
		return false
	}
	mut root := clean_id
	for tc.valid_node_id(root) && tc.a.node(root).kind in [.selector, .index]
		&& tc.a.node(root).children_count > 0 {
		root = tc.ownership_unwrap_expr(tc.a.child(tc.a.node(root), 0))
		if tc.valid_node_id(root) && unalias_type(tc.resolve_type(root)) is Pointer {
			return false
		}
	}
	if !tc.valid_node_id(root) || tc.a.node(root).kind != .ident {
		return false
	}
	name := tc.a.node(root).value
	if !tc.name_has_local_binding(name) || tc.ident_is_global_binding(name) {
		return false
	}
	typ := tc.resolve_type(clean_id)
	if unalias_type(typ) is Pointer || !tc.ownership_type_requires_destruction(typ) {
		return false
	}
	// A sum with a pointer variant keeps the identity of its pointer.
	mut seen := map[u32]bool{}
	if tc.ownership_owned_storage_contains_pointer_sum(typ, 0, mut seen) {
		return false
	}
	if _ := tc.ownership_borrowed_copy_missing_clone(clean_id, typ) {
		return false
	}
	mut clone_seen := map[u64]bool{}
	if _ := tc.ownership_default_clone_missing_method_inner(typ, false, mut clone_seen) {
		return false
	}
	seen.clear()
	if tc.ownership_type_has_handle_drop(typ, mut seen) {
		return false
	}
	mut st := tc.ownership_state()
	st.borrowed_projection_actions[int(id)] = .clone_value
	st.borrowed_projection_actions[int(clean_id)] = .clone_value
	return true
}

// ownership_autofree_copy_retained_args copies the string locals and parameters that a call
// stores without a copy of its own, under -autofree: the value that `insert`, `prepend`,
// `try_insert`, `try_push` or `push_many` puts in an array or a channel, and an argument of a
// generic parameter, whose callee does not know that it stores a string, or of a variadic one,
// when the callee stores or returns the array of the arguments. Their owner still frees the
// original.
fn (mut tc TypeChecker) ownership_autofree_copy_retained_args(id flat.NodeId, node flat.Node, info CallInfo) {
	// ownership_autofree_detach_spawn_args copies the arguments of a spawned call.
	if node.children_count < 2 || tc.ownership_cur_fn_is_manualfree()
		|| tc.call_is_direct_spawn_child(id) {
		return
	}
	tc.ownership_autofree_copy_field_args(id, node, info)
	callee := tc.a.child_node(&node, 0)
	if callee.kind == .selector && callee.children_count > 0
		&& callee.value in ['insert', 'prepend', 'try_insert', 'try_push', 'push_many'] {
		recv_type := unalias_and_unwrap_pointer_type(tc.resolve_type(tc.a.child(callee, 0)))
		if recv_type is Channel || (recv_type is Array && (info.name == ''
			|| checker_is_raw_collection_method_name(info.name, 'array.'))) {
			value_idx := if callee.value in ['insert', 'try_insert'] { 2 } else { 1 }
			if node.children_count > value_idx {
				value_id := tc.a.child(&node, value_idx)
				if callee.value == 'push_many' {
					tc.ownership_autofree_copy_pushed_local(value_id)
				} else {
					tc.ownership_autofree_copy_retained_value(value_id, none)
				}
			}
			return
		}
	}
	call_name := if info.name.len > 0 { info.name } else { tc.ownership_call_name(id) }
	if call_name == '' {
		return
	}
	for i in 1 .. node.children_count {
		arg_id := tc.a.child(&node, i)
		if tc.a.node(arg_id).kind == .field_init {
			continue
		}
		value_id := tc.call_arg_value(arg_id)
		if unalias_type(tc.resolve_type(value_id)) !is String
			&& tc.ownership_sum_constructor_payload(value_id) == none {
			continue
		}
		decl := tc.visible_mutation_fn_decl(call_name, '') or { return }
		param_idx := tc.ownership_call_arg_decl_param_idx(info, i) +
			tc.ownership_call_arg_shift(node, info)
		if param := tc.ownership_checked_param(decl.idx, param_idx) {
			tc.ownership_autofree_copy_retained_value(arg_id, OwnershipCheckedArg{
				decl:  decl.idx
				param: param
			})
		}
	}
}

// ownership_autofree_copy_field_args copies the string locals and parameters that the named
// arguments of a call, as in `f(name: s)`, store in the struct that the call makes, unless the
// callee is proven to only read that struct.
fn (mut tc TypeChecker) ownership_autofree_copy_field_args(id flat.NodeId, node flat.Node, info CallInfo) {
	mut checked_arg := ?OwnershipCheckedArg(none)
	mut looked_up := false
	for i in 1 .. node.children_count {
		arg_id := tc.a.child(&node, i)
		if tc.a.node(arg_id).kind != .field_init {
			continue
		}
		if !looked_up {
			looked_up = true
			call_name := if info.name.len > 0 { info.name } else { tc.ownership_call_name(id) }
			param_idx := tc.collapsed_call_arg_param_idx(node, info)
			if call_name != '' && param_idx >= 0 && param_idx < info.params.len {
				if decl := tc.visible_mutation_fn_decl(call_name, '') {
					checked_arg = OwnershipCheckedArg{
						decl:        decl.idx
						param:       param_idx
						struct_type: info.params[param_idx].source_type_id()
					}
				}
			}
		}
		tc.ownership_autofree_copy_retained_value(arg_id, checked_arg)
	}
}

// ownership_checked_param returns the index of the by-value parameter that receives the
// argument `param_idx` of the function `decl`, when that is a generic or a variadic parameter,
// whose value the callee can store without a copy.
fn (tc &TypeChecker) ownership_checked_param(decl int, param_idx int) ?int {
	fn_node := tc.a.node(flat.NodeId(decl))
	mut current := -1
	mut last := flat.empty_node
	for i in 0 .. fn_node.children_count {
		child_id := tc.a.child(fn_node, i)
		child := tc.a.node(child_id)
		if child.kind != .param {
			continue
		}
		current++
		last = child_id
		if current == param_idx {
			break
		}
	}
	if !tc.valid_node_id(last) {
		return none
	}
	param := tc.a.node(last)
	type_name := flat.source_type_name(param.typ)
	if param.is_mut || param.op == .amp || type_name.starts_with('&') {
		return none
	}
	if !type_name.starts_with('...') && !tc.type_text_has_generic_placeholder(param.typ) {
		return none
	}
	return current
}

// ownership_autofree_copy_retained_value copies the string that `id` reads from a local or a
// parameter, also as the result of a branch. With `checked_arg`, the copy is only made when
// ownership_prepare_temporaries cannot prove that the callee just reads the argument.
fn (mut tc TypeChecker) ownership_autofree_copy_retained_value(id flat.NodeId, checked_arg ?OwnershipCheckedArg) {
	value_id := tc.call_arg_value(id)
	clean_id := tc.ownership_unwrap_expr(value_id)
	if !tc.valid_node_id(clean_id) {
		return
	}
	node := tc.a.nodes[int(clean_id)]
	match node.kind {
		.if_expr, .match_stmt {
			for i in 1 .. node.children_count {
				branch_id := tc.a.child(&node, i)
				tc.ownership_autofree_copy_retained_value(if tc.a.node(branch_id).kind == .if_expr {
					branch_id
				} else {
					tc.branch_tail_expr_id(branch_id)
				}, checked_arg)
			}
		}
		.or_expr {
			if node.children_count > 1 && node.value !in ['!', '?'] {
				tc.ownership_autofree_copy_retained_value(tc.branch_tail_expr_id(tc.a.child(&node,
					1)), checked_arg)
			}
		}
		.ident {
			if !tc.ownership_autofree_is_string_local(clean_id) {
				return
			}
			mut st := tc.ownership_state()
			for source_id in [id, value_id, clean_id] {
				st.literal_sharing_args[int(source_id)] = true
				if arg := checked_arg {
					st.autofree_checked_args[int(source_id)] = arg
				} else {
					st.borrowed_projection_actions[int(source_id)] = .clone_value
				}
			}
		}
		else {
			// A sum constructor such as `Sum(s)` is lowered from the cast, which takes the copy.
			payload_id := tc.ownership_sum_constructor_payload(clean_id) or { return }
			tc.ownership_autofree_copy_retained_value(payload_id, checked_arg)
			mut st := tc.ownership_state()
			if st.literal_sharing_args[int(payload_id)] {
				st.literal_sharing_args[int(clean_id)] = true
			}
			if arg := st.autofree_checked_args[int(payload_id)] {
				st.autofree_checked_args[int(clean_id)] = arg
			} else if action := st.borrowed_projection_actions[int(payload_id)] {
				st.borrowed_projection_actions[int(clean_id)] = action
			}
		}
	}
}

// ownership_autofree_send copies the string parameter that `ch <- s` sends, because the
// caller still frees it. An owned local moves into the channel.
fn (mut tc TypeChecker) ownership_autofree_send(id flat.NodeId) {
	if !tc.autofree_mode || tc.ownership_effects_disabled() || tc.ownership_cur_fn_is_manualfree()
		|| tc.ownership_expr_ident_name(id) in tc.ownership_state().owned_vars {
		return
	}
	tc.ownership_autofree_copy_retained_value(id, none)
}

// ownership_autofree_copy_pushed_local copies the string local `s` of `a.push_many(&s, 1)`.
fn (mut tc TypeChecker) ownership_autofree_copy_pushed_local(id flat.NodeId) {
	clean_id := tc.ownership_unwrap_expr(tc.call_arg_value(id))
	if !tc.valid_node_id(clean_id) {
		return
	}
	node := tc.a.nodes[int(clean_id)]
	if node.kind == .prefix && node.op == .amp && node.children_count == 1
		&& tc.ownership_autofree_is_string_local(tc.a.child(&node, 0)) {
		mut st := tc.ownership_state()
		st.borrowed_projection_actions[int(clean_id)] = .clone_value
		st.literal_sharing_args[int(clean_id)] = true
	}
}

fn (tc &TypeChecker) ownership_autofree_is_string_local(id flat.NodeId) bool {
	name := tc.a.node(id).value
	return tc.a.node(id).kind == .ident && name != '' && tc.name_has_local_binding(name)
		&& !tc.ident_is_global_binding(name) && unalias_type(tc.resolve_type(id)) is String
}

// ownership_append_many_source_type returns the type of the right operand when `<<` appends
// its elements rather than the array itself.
fn (mut tc TypeChecker) ownership_append_many_source_type(array_id flat.NodeId, elem_id flat.NodeId) ?Type {
	rhs_type := unwrap_pointer(tc.resolve_type(elem_id))
	if rhs_type is Array
		&& !semantic_types_equal(rhs_type, tc.ownership_array_append_elem_type(array_id, elem_id)) {
		return rhs_type
	}
	return none
}

fn (mut tc TypeChecker) ownership_mark_array_append_element(array_name string, array_id flat.NodeId, elem_id flat.NodeId, pos flat.NodeId) {
	elem_key := tc.ownership_array_append_key(array_name)
	elem_type := tc.ownership_array_append_elem_type(array_id, elem_id)
	// A loop binding may be dropped immediately after the append. Keep its
	// projected field alive in the destination array.
	if tc.autofree_mode {
		name := tc.ownership_expr_ident_name(elem_id)
		if name.contains('.') {
			root := name.all_before('.').all_before('[')
			if binding := tc.ownership_state().owned_vars[root] {
				parent := tc.direct_parent_id(binding)
				if tc.valid_node_id(parent) && tc.a.node(parent).kind == .for_in_stmt
					&& tc.ownership_clone_autofree_owned_field_read(elem_id, name, elem_type) {
					tc.ownership_mark_owned(elem_key, elem_type, pos)
					return
				}
			}
		}
	}
	if typ := tc.ownership_autofree_element_clone(elem_id, elem_id) {
		tc.ownership_mark_owned(elem_key, typ, pos)
		return
	}
	if tc.ownership_mark_storage_from_expr(elem_key, elem_id, elem_type, pos) {
		return
	}
	mut st := tc.ownership_state()
	st.owned_vars.delete(elem_key)
	st.owned_var_types.delete(elem_key)
	st.moved_vars.delete(elem_key)
}

fn (mut tc TypeChecker) ownership_mark_array_insert_prepend_arg(node flat.Node, call_name string, param_idx int, arg_id flat.NodeId, pos flat.NodeId) bool {
	if (call_name == 'array.insert' && param_idx != 2)
		|| (call_name == 'array.prepend' && param_idx != 1) {
		return false
	}
	if call_name !in ['array.insert', 'array.prepend'] {
		return false
	}
	recv_id := tc.ownership_call_receiver_id(node) or { return false }
	array_name := tc.ownership_expr_ident_name(recv_id)
	if array_name.len == 0 {
		return false
	}
	tc.ownership_check_reassign(array_name, pos)
	elem_type := tc.ownership_array_append_elem_type(recv_id, arg_id)
	temp_name := '${tc.ownership_state().cur_fn}__array_insert_${int(pos)}'
	marked := tc.ownership_mark_storage_from_expr(temp_name, arg_id, elem_type, pos)
	if insert_idx := tc.ownership_array_insert_prepend_index(node, call_name) {
		tc.ownership_shift_array_elements_for_insert(array_name, insert_idx)
	}
	elem_key := tc.ownership_array_insert_prepend_key(array_name, node, call_name)
	tc.ownership_commit_multi_assign_temp(temp_name, elem_key, pos)
	tc.ownership_clear_temp_storage(temp_name)
	tc.ownership_update_array_length_after_array_insert(array_name)
	return marked
}

fn (mut tc TypeChecker) ownership_array_insert_prepend_key(array_name string, node flat.Node, call_name string) string {
	if insert_idx := tc.ownership_array_insert_prepend_index(node, call_name) {
		return '${array_name}[${insert_idx}]'
	}
	return '${array_name}[*]'
}

fn (mut tc TypeChecker) ownership_array_insert_prepend_index(node flat.Node, call_name string) ?int {
	if call_name == 'array.prepend' {
		return 0
	}
	if call_name != 'array.insert' || node.children_count <= 1 {
		return none
	}
	index_id := tc.call_arg_value(tc.a.child(&node, 1))
	index := tc.ownership_index_key_part(index_id)
	if index.len == 0 || !index.is_int() {
		return none
	}
	return index.int()
}

fn (mut tc TypeChecker) ownership_update_array_length_after_array_insert(array_name string) {
	mut st := tc.ownership_state()
	if length := st.array_lengths[array_name] {
		st.array_lengths[array_name] = length + 1
	}
}

fn (mut tc TypeChecker) ownership_shift_array_elements_for_insert(array_name string, insert_idx int) {
	if array_name == '' || insert_idx < 0 {
		return
	}
	mut st := tc.ownership_state()
	mut names := map[string]bool{}
	for name, _ in st.owned_vars {
		if _ := ownership_shifted_array_storage_key(name, array_name, insert_idx) {
			names[name] = true
		}
	}
	for name, _ in st.owned_var_types.ids {
		if _ := ownership_shifted_array_storage_key(name, array_name, insert_idx) {
			names[name] = true
		}
	}
	for name, _ in st.moved_vars {
		if _ := ownership_shifted_array_storage_key(name, array_name, insert_idx) {
			names[name] = true
		}
	}
	mut entries := []OwnershipArrayShiftEntry{}
	for name, _ in names {
		new_name := ownership_shifted_array_storage_key(name, array_name, insert_idx) or {
			continue
		}
		entries << OwnershipArrayShiftEntry{
			old_name:  name
			new_name:  new_name
			had_owned: name in st.owned_vars
			owned_pos: st.owned_vars[name] or { flat.empty_node }
			had_type:  st.owned_var_types.contains(name)
			type_name: st.owned_var_types.type_id(name) or { u32(0) }
			had_moved: name in st.moved_vars
			moved:     st.moved_vars[name] or { MovedVar{} }
		}
	}
	for entry in entries {
		st.owned_vars.delete(entry.old_name)
		st.owned_var_types.delete(entry.old_name)
		st.moved_vars.delete(entry.old_name)
	}
	for entry in entries {
		if entry.had_owned {
			st.owned_vars[entry.new_name] = entry.owned_pos
		}
		if entry.had_type {
			st.owned_var_types.set_id(entry.new_name, entry.type_name)
		}
		if entry.had_moved {
			st.moved_vars[entry.new_name] = entry.moved
		}
	}
}

fn ownership_shifted_array_storage_key(name string, array_name string, insert_idx int) ?string {
	if name == '' || array_name == '' || insert_idx < 0
		|| !ownership_storage_key_is_descendant(name, array_name) {
		return none
	}
	suffix := name[array_name.len..]
	index_part, rest := ownership_split_first_index_suffix(suffix)
	idx := ownership_index_segment_int(index_part) or { return none }
	if idx < insert_idx {
		return none
	}
	return '${array_name}[${idx + 1}]${rest}'
}

fn (mut tc TypeChecker) ownership_shift_array_elements_after_pop_left(array_name string) {
	if array_name == '' {
		return
	}
	mut st := tc.ownership_state()
	mut names := map[string]bool{}
	for name, _ in st.owned_vars {
		if _ := ownership_pop_left_shifted_array_storage_key(name, array_name) {
			names[name] = true
		}
	}
	for name, _ in st.owned_var_types.ids {
		if _ := ownership_pop_left_shifted_array_storage_key(name, array_name) {
			names[name] = true
		}
	}
	for name, _ in st.moved_vars {
		if _ := ownership_pop_left_shifted_array_storage_key(name, array_name) {
			names[name] = true
		}
	}
	mut entries := []OwnershipArrayShiftEntry{}
	for name, _ in names {
		new_name := ownership_pop_left_shifted_array_storage_key(name, array_name) or { continue }
		entries << OwnershipArrayShiftEntry{
			old_name:  name
			new_name:  new_name
			had_owned: name in st.owned_vars
			owned_pos: st.owned_vars[name] or { flat.empty_node }
			had_type:  st.owned_var_types.contains(name)
			type_name: st.owned_var_types.type_id(name) or { u32(0) }
			had_moved: name in st.moved_vars
			moved:     st.moved_vars[name] or { MovedVar{} }
		}
	}
	for entry in entries {
		st.owned_vars.delete(entry.old_name)
		st.owned_var_types.delete(entry.old_name)
		st.moved_vars.delete(entry.old_name)
	}
	for entry in entries {
		if entry.had_owned {
			st.owned_vars[entry.new_name] = entry.owned_pos
		}
		if entry.had_type {
			st.owned_var_types.set_id(entry.new_name, entry.type_name)
		}
		if entry.had_moved {
			st.moved_vars[entry.new_name] = entry.moved
		}
	}
}

fn ownership_pop_left_shifted_array_storage_key(name string, array_name string) ?string {
	if name == '' || array_name == ''
		|| !ownership_storage_key_is_descendant(name, array_name) {
		return none
	}
	suffix := name[array_name.len..]
	index_part, rest := ownership_split_first_index_suffix(suffix)
	idx := ownership_index_segment_int(index_part) or { return none }
	if idx <= 0 {
		return none
	}
	return '${array_name}[${idx - 1}]${rest}'
}

fn (mut tc TypeChecker) ownership_mark_array_append_array(array_name string, rhs_id flat.NodeId, pos flat.NodeId, record_id flat.NodeId) bool {
	if array_name == '' {
		return false
	}
	_ = tc.ownership_borrowed_projection_action(rhs_id, pos)
	rhs_id_unwrapped := tc.ownership_unwrap_expr(rhs_id)
	if !tc.valid_node_id(rhs_id_unwrapped) {
		return false
	}
	node := tc.a.nodes[int(rhs_id_unwrapped)]
	dst_len := tc.ownership_state().array_lengths[array_name] or { -1 }
	mut source_len := -1
	mut marked := false
	if node.kind == .array_literal {
		source_len = node.children_count
		for i in 0 .. node.children_count {
			elem_id := tc.a.child(&node, i)
			elem_key := ownership_array_append_target_key(array_name, dst_len, i)
			elem_type := tc.resolve_type(elem_id)
			if tc.ownership_mark_storage_from_expr(elem_key, elem_id, elem_type, pos) {
				marked = true
				continue
			}
			mut st := tc.ownership_state()
			st.owned_vars.delete(elem_key)
			st.owned_var_types.delete(elem_key)
			st.moved_vars.delete(elem_key)
		}
		tc.ownership_update_array_length_after_array_append(array_name, dst_len, source_len)
		return marked
	}
	source_name := tc.ownership_expr_ident_name(rhs_id_unwrapped)
	if source_name.len == 0 {
		tc.ownership_consume_expr(rhs_id_unwrapped, 'array append', pos)
		mut st := tc.ownership_state()
		st.array_lengths.delete(array_name)
		return false
	}
	source_len = tc.ownership_state().array_lengths[source_name] or { -1 }
	for source in tc.ownership_owned_descendant_names(source_name) {
		suffix := source[source_name.len..]
		source_index, rest := ownership_split_first_index_suffix(suffix)
		if source_index.len == 0 {
			continue
		}
		target_key :=
			ownership_array_append_target_key_from_segment(array_name, dst_len, source_index) + rest
		type_name := tc.ownership_type_name_for_var(source)
		if tc.ownership_move_var_result(source, target_key, pos, false, '', true) {
			tc.ownership_mark_owned_name(target_key, type_name, pos)
			marked = true
		}
	}
	// A source root that the function drops, but whose elements were not tracked
	// individually (an array literal owns only its root), still owns the
	// elements the destination now holds. Lowering empties that source before
	// its cleanup runs, so the transferred elements are released once. Tracked
	// elements were moved one by one above, which the cleanup already respects.
	// Plain data needs no transfer: both arrays may keep sharing it. -autofree
	// keeps V's aliasing semantics, so the source must stay readable there: its
	// elements could not be cloned (see ownership_clone_autofree_owned_array_append),
	// so the destination becomes their single cleanup owner and the source is
	// left to leak, still readable, instead of releasing them a second time.
	rhs_type := unwrap_pointer(tc.resolve_type(rhs_id))
	needs_transfer := !marked && rhs_type is Array
		&& tc.ownership_type_requires_destruction(rhs_type.elem_type)
	if needs_transfer && source_name in tc.ownership_state().owned_vars
		&& tc.ownership_live_drop_entry(source_name) != none {
		if tc.autofree_mode {
			tc.ownership_consume_expr(rhs_id_unwrapped, 'array append', pos)
		} else {
			tc.ownership_state().append_element_move_sources[int(record_id)] = source_name
		}
	}
	tc.ownership_update_array_length_after_array_append(array_name, dst_len, source_len)
	return marked
}

fn (mut tc TypeChecker) ownership_update_array_length_after_array_append(array_name string, dst_len int, source_len int) {
	mut st := tc.ownership_state()
	if dst_len >= 0 && source_len >= 0 {
		st.array_lengths[array_name] = dst_len + source_len
		return
	}
	st.array_lengths.delete(array_name)
}

fn ownership_array_append_target_key(array_name string, dst_len int, source_index int) string {
	if array_name == '' || dst_len < 0 || source_index < 0 {
		return '${array_name}[*]'
	}
	return '${array_name}[${dst_len + source_index}]'
}

fn ownership_array_append_target_key_from_segment(array_name string, dst_len int, source_index string) string {
	idx := ownership_index_segment_int(source_index) or { return '${array_name}[*]' }
	return ownership_array_append_target_key(array_name, dst_len, idx)
}

fn ownership_map_key_storage_name(map_name string) string {
	return ownership_map_key_storage_suffix(map_name)
}

fn ownership_map_key_storage_suffix(base_suffix string) string {
	return '${base_suffix}.__key[*]'
}

fn ownership_split_first_index_suffix(suffix string) (string, string) {
	if suffix == '' || !suffix.starts_with('[') {
		return '', suffix
	}
	close_idx := suffix.index(']') or { return '', suffix }
	return suffix[..close_idx + 1], suffix[close_idx + 1..]
}

fn ownership_index_segment_int(segment string) ?int {
	if segment.len < 3 || segment[0] != `[` || segment[segment.len - 1] != `]` {
		return none
	}
	inner := segment[1..segment.len - 1]
	if !inner.is_int() {
		return none
	}
	return inner.int()
}

fn (mut tc TypeChecker) ownership_array_append_elem_type(array_id flat.NodeId, elem_id flat.NodeId) Type {
	clean := unwrap_pointer(tc.resolve_type(array_id))
	if clean is Array {
		return array_elem_type(clean)
	}
	return tc.resolve_type(elem_id)
}

fn (mut tc TypeChecker) ownership_array_append_key(array_name string) string {
	mut st := tc.ownership_state()
	idx := st.array_lengths[array_name] or { return '${array_name}[*]' }
	st.array_lengths[array_name] = idx + 1
	return '${array_name}[${idx}]'
}

fn (mut tc TypeChecker) ownership_mark_map_literal_entries(lhs_name string, rhs_id flat.NodeId, pos flat.NodeId) bool {
	return tc.ownership_mark_map_literal_entries_with_mode(lhs_name, rhs_id, pos, true)
}

fn (mut tc TypeChecker) ownership_mark_map_literal_entries_with_mode(lhs_name string, rhs_id flat.NodeId, pos flat.NodeId, clear_unowned bool) bool {
	if lhs_name == '' {
		return false
	}
	id := tc.ownership_unwrap_expr(rhs_id)
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind != .map_init {
		return false
	}
	mut marked := false
	mut start_i := 0
	if node.children_count > 0 {
		first := tc.a.child_node(&node, 0)
		if first.kind == .prefix && first.value == '...' && first.children_count > 0 {
			spread_type := unwrap_pointer(tc.resolve_type(tc.a.child(first, 0)))
			if map_type := map_type_from_receiver(spread_type) {
				if tc.ownership_type_requires_destruction(map_type.key_type)
					|| tc.ownership_type_requires_destruction(map_type.value_type) {
					marked = true
				}
			}
			start_i = 2
		}
	}
	for i := start_i; i < node.children_count; i += 2 {
		key_id := tc.a.child(&node, i)
		key_type := tc.resolve_type(key_id)
		// Map storage clones every key (map.set calls clone_fn), so a key read
		// from existing storage stays owned by its source expression, exactly as
		// `values[key] = value` leaves `key` usable. Only a fresh temporary is
		// handed to the map's key storage for cleanup.
		if tc.ownership_expr_ident_name(key_id).len > 0 {
			tc.ownership_check_expr(key_id)
		} else {
			key_entry := ownership_map_key_storage_name(lhs_name)
			if tc.ownership_mark_storage_from_expr_with_mode(key_entry, key_id, key_type, pos, clear_unowned) {
				marked = true
			}
		}
		key_part := tc.ownership_index_key_part(key_id)
		if key_part.len == 0 || i + 1 >= node.children_count {
			continue
		}
		value_id := tc.a.child(&node, i + 1)
		entry_key := '${lhs_name}[${key_part}]'
		value_type := tc.resolve_type(value_id)
		if tc.ownership_mark_storage_from_expr_with_mode(entry_key, value_id, value_type, pos, clear_unowned) {
			marked = true
			continue
		}
		if !clear_unowned {
			continue
		}
		mut st := tc.ownership_state()
		st.owned_vars.delete(entry_key)
		st.owned_var_types.delete(entry_key)
		st.moved_vars.delete(entry_key)
	}
	return marked
}

fn (mut tc TypeChecker) ownership_mark_struct_literal_fields(lhs_name string, rhs_id flat.NodeId, pos flat.NodeId) bool {
	return tc.ownership_mark_struct_literal_fields_with_mode(lhs_name, rhs_id, pos, true)
}

fn (mut tc TypeChecker) ownership_mark_struct_literal_fields_with_mode(lhs_name string, rhs_id flat.NodeId, pos flat.NodeId, clear_unowned bool) bool {
	if lhs_name == '' {
		return false
	}
	id := tc.ownership_unwrap_expr(rhs_id)
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .assoc {
		return tc.ownership_mark_assoc_literal_fields_with_mode(lhs_name, id, pos, clear_unowned)
	}
	if node.kind != .struct_init {
		return false
	}
	init_type := tc.parse_type(node.source_value_id())
	if init_type !is Struct {
		return false
	}
	fields := tc.structs[(init_type as Struct).source_type_id()] or { []StructField{} }
	mut marked := false
	mut explicit_fields := map[string]bool{}
	for i in 0 .. node.children_count {
		field_id := tc.a.child(&node, i)
		field := tc.a.nodes[int(field_id)]
		if field.kind != .field_init || field.children_count == 0 {
			continue
		}
		mut field_name := field.value
		if field_name.len == 0 && i < fields.len {
			field_name = fields[i].name
		}
		if field_name.len == 0 {
			continue
		}
		explicit_fields[field_name] = true
		field_key := '${lhs_name}.${field_name}'
		value_id := tc.a.child(&field, 0)
		field_type := if field_name.len > 0 {
			tc.struct_field_type((init_type as Struct).source_type_id(), field_name) or {
				tc.resolve_type(value_id)
			}
		} else {
			tc.resolve_type(value_id)
		}
		if tc.ownership_mark_storage_from_expr_with_mode(field_key, value_id, field_type, pos, clear_unowned) {
			marked = true
			continue
		}
		if !clear_unowned {
			continue
		}
		mut st := tc.ownership_state()
		st.owned_vars.delete(field_key)
		st.owned_var_types.delete(field_key)
		st.moved_vars.delete(field_key)
	}
	if decl := tc.ownership_struct_decl_node((init_type as Struct).source_type_id()) {
		for i in 0 .. decl.children_count {
			field := tc.a.child_node(decl, i)
			if field.kind != .field_decl || field.children_count == 0 || field.value.len == 0 {
				continue
			}
			if field.value in explicit_fields {
				continue
			}
			field_key := '${lhs_name}.${field.value}'
			default_id := tc.a.child(field, 0)
			field_type := tc.struct_field_type((init_type as Struct).source_type_id(), field.value) or {
				*tc.parse_type(field.typ)
			}
			if tc.ownership_mark_storage_from_expr_with_mode(field_key, default_id, field_type, pos, clear_unowned) {
				marked = true
				continue
			}
			if !clear_unowned {
				continue
			}
			mut st := tc.ownership_state()
			st.owned_vars.delete(field_key)
			st.owned_var_types.delete(field_key)
			st.moved_vars.delete(field_key)
		}
	}
	return marked
}

fn (mut tc TypeChecker) ownership_mark_assoc_literal_fields_with_mode(lhs_name string, rhs_id flat.NodeId, pos flat.NodeId, clear_unowned bool) bool {
	if lhs_name == '' {
		return false
	}
	id := tc.ownership_unwrap_expr(rhs_id)
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind != .assoc || node.children_count == 0 {
		return false
	}
	init_type := tc.resolve_type(id)
	if init_type !is Struct {
		return false
	}
	fields := tc.structs[(init_type as Struct).source_type_id()] or { []StructField{} }
	mut explicit_fields := map[string]bool{}
	for i in 1 .. node.children_count {
		field_id := tc.a.child(&node, i)
		field := tc.a.nodes[int(field_id)]
		if field.kind != .field_init || field.children_count == 0 {
			continue
		}
		mut field_name := field.value
		field_idx := i - 1
		if field_name.len == 0 && field_idx < fields.len {
			field_name = fields[field_idx].name
		}
		if field_name.len > 0 {
			explicit_fields[field_name] = true
		}
	}
	base_id := tc.a.child(&node, 0)
	base_name := tc.ownership_expr_ident_name(base_id)
	mut marked := false
	if tc.ownership_autofree_clone_elem_copy(base_id, base_name) {
		// Autofree keeps V1's aliasing semantics (see ownership_report_moved): the
		// update leaves the container element in its container, as with
		// `x := values[i]`, and copies a clone of it.
		tc.ownership_mark_owned(lhs_name, init_type, pos)
		marked = true
	} else if base_name != lhs_name && tc.ownership_assoc_copies_reference(base_id) {
		tc.ownership_mark_owned(lhs_name, init_type, pos)
		marked = true
	} else if tc.ownership_clone_value_param_field_store('&.', base_id) {
		// The caller still owns the field of its argument, so the update copies it.
		tc.ownership_mark_owned(lhs_name, init_type, pos)
		marked = true
	} else if base_name.len > 0 {
		tc.ownership_reject_global_move(base_name, pos, lhs_name, false)
		mut st := tc.ownership_state()
		// Under -autofree the fields the literal doesn't set are copied from the
		// variable, which is still used, and freed, by its owner.
		// `builtin` updates its own headers on purpose (`array{...a}` in `grown()` shares
		// the buffer), so its struct updates are left as they are.
		// A local owned outside an enclosing loop is spread again by the next iteration,
		// so each update gets its own copy of the inherited fields too.
		copied := tc.autofree_mode && tc.cur_module != 'builtin'
			&& tc.ownership_mark_autofree_field_copy(lhs_name, base_id, tc.ownership_unwrap_expr(base_id), pos,
				tc.ownership_owned_outside_loop(base_name)
					|| tc.ownership_assoc_stores_base_part(node, base_name))
		if copied {
			marked = true
		} else if base_name in st.owned_vars {
			source_type := tc.ownership_type_for_var(base_name, init_type)
			if tc.ownership_move_var_result(base_name, lhs_name, pos, false, '', true) {
				tc.ownership_note_moved_assoc_base(base_name, base_id, explicit_fields)
				tc.ownership_mark_owned(lhs_name, source_type, pos)
				marked = true
			}
		}
		if !copied
			&& tc.ownership_transfer_assoc_base_descendants(base_name, lhs_name, explicit_fields, pos) {
			marked = true
		}
	} else if tc.ownership_mark_storage_from_expr_with_mode(lhs_name, base_id, init_type, pos, clear_unowned) {
		marked = true
	}
	for i in 1 .. node.children_count {
		field_id := tc.a.child(&node, i)
		field := tc.a.nodes[int(field_id)]
		if field.kind != .field_init || field.children_count == 0 {
			continue
		}
		mut field_name := field.value
		field_idx := i - 1
		if field_name.len == 0 && field_idx < fields.len {
			field_name = fields[field_idx].name
		}
		if field_name.len == 0 {
			continue
		}
		field_key := '${lhs_name}.${field_name}'
		if clear_unowned {
			tc.ownership_clear_temp_storage(field_key)
		}
		value_id := tc.a.child(&field, 0)
		field_type := tc.struct_field_type((init_type as Struct).source_type_id(), field_name) or {
			tc.resolve_type(value_id)
		}
		if tc.ownership_mark_storage_from_expr_with_mode(field_key, value_id, field_type, pos, clear_unowned) {
			marked = true
			continue
		}
		if clear_unowned {
			tc.ownership_clear_temp_storage(field_key)
		}
	}
	return marked
}

fn (mut tc TypeChecker) ownership_transfer_assoc_base_descendants(source_prefix string, target_prefix string, explicit_fields map[string]bool, pos flat.NodeId) bool {
	if source_prefix == '' || target_prefix == '' || source_prefix == target_prefix {
		return false
	}
	mut moved_any := false
	for source_name in tc.ownership_owned_descendant_names(source_prefix) {
		if ownership_assoc_base_descendant_overridden(source_prefix, source_name, explicit_fields) {
			continue
		}
		suffix := source_name[source_prefix.len..]
		target_name := target_prefix + suffix
		type_name := tc.ownership_type_name_for_var(source_name)
		if tc.ownership_move_var_result(source_name, target_name, pos, false, '', true) {
			tc.ownership_mark_owned_name(target_name, type_name, pos)
			moved_any = true
		}
	}
	return moved_any
}

fn ownership_assoc_base_descendant_overridden(source_prefix string, source_name string, explicit_fields map[string]bool) bool {
	for field_name, _ in explicit_fields {
		if ownership_storage_keys_overlap(source_name, '${source_prefix}.${field_name}') {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) ownership_struct_decl_node(struct_name_id u32) ?flat.Node {
	target_id := ownership_generic_base_type_name(struct_name_id)
	if decl := tc.source_struct_decl_for_name(target_id) {
		return decl
	}
	// Keep the historical spelling fallback for synthesized declarations that
	// were appended after the immutable source declaration index was built.
	mut cur_module := ''
	for i in tc.top_level_idx {
		node := tc.a.nodes[i]
		match node.kind {
			.module_decl {
				cur_module = node.value
			}
			.struct_decl {
				// `ownership_qualify_name(cur_module, node.value)` is one of these two.
				name_id := node.source_value_id()
				module_qname_id := if cur_module.len > 0 {
					flat.source_type_composition_two(.qualified, flat.source_type_id(cur_module),
						name_id)
				} else {
					name_id
				}
				if target_id == ownership_generic_base_type_name(module_qname_id)
					|| target_id == ownership_generic_base_type_name(name_id) {
					return node
				}
			}
			else {}
		}
	}
	return none
}

fn (mut tc TypeChecker) ownership_mark_aggregate_literal_storage(target_name string, expr_id flat.NodeId, pos flat.NodeId, clear_unowned bool) bool {
	if !tc.valid_node_id(expr_id) {
		return false
	}
	node := tc.a.nodes[int(expr_id)]
	match node.kind {
		.array_literal {
			return tc.ownership_mark_array_literal_elements_with_mode(target_name, expr_id, pos, clear_unowned)
		}
		.array_init {
			return tc.ownership_mark_array_init_elements_with_mode(target_name, expr_id, pos, clear_unowned)
		}
		.map_init {
			return tc.ownership_mark_map_literal_entries_with_mode(target_name, expr_id, pos, clear_unowned)
		}
		.struct_init {
			return tc.ownership_mark_struct_literal_fields_with_mode(target_name, expr_id, pos, clear_unowned)
		}
		.assoc {
			return tc.ownership_mark_assoc_literal_fields_with_mode(target_name, expr_id, pos, clear_unowned)
		}
		else {}
	}

	return false
}

// ownership_clone_dropped_local_fields_in_args clones the fields of dropped locals that
// a literal argument copies, as `f(Element(Unique{columns: [column.name]}))` does. The
// callee may store the argument after the caller dropped the local.
fn (mut tc TypeChecker) ownership_clone_dropped_local_fields_in_args(node flat.Node) {
	if !tc.autofree_mode {
		return
	}
	for i in 1 .. node.children_count {
		arg_id := tc.ownership_unwrap_expr(tc.call_arg_value(tc.a.child(&node, i)))
		if !tc.valid_node_id(arg_id) {
			continue
		}
		payload := tc.ownership_sum_constructor_payload(arg_id) or { arg_id }
		clean := tc.ownership_unwrap_expr(payload)
		if tc.valid_node_id(clean) && tc.a.nodes[int(clean)].kind in [.struct_init, .array_literal,
			.assoc] {
			tc.ownership_clone_dropped_local_fields_in(payload)
		}
	}
}

// ownership_clone_dropped_local_fields_in clones the fields of dropped locals that a
// literal wrapped in a sum type (`Element(Unique{columns: [column.name]})`) copies, as
// ownership_clone_field_of_dropped_local does for a literal that isn't wrapped.
fn (mut tc TypeChecker) ownership_clone_dropped_local_fields_in(id flat.NodeId) {
	value_id := tc.ownership_unwrap_expr(id)
	if !tc.autofree_mode || !tc.valid_node_id(value_id) {
		return
	}
	node := tc.a.nodes[int(value_id)]
	match node.kind {
		.struct_init, .array_literal, .assoc {
			for i in 0 .. node.children_count {
				tc.ownership_clone_dropped_local_fields_in(tc.a.child(&node, i))
			}
		}
		.field_init {
			if node.children_count > 0 {
				tc.ownership_clone_dropped_local_fields_in(tc.a.child(&node, 0))
			}
		}
		.selector {
			_ = tc.ownership_clone_field_of_dropped_local(id, value_id, tc.ownership_expr_ident_name(value_id))
		}
		else {}
	}
}

// ownership_clone_field_of_dropped_local makes a stored copy of `b.f` (or `b.f.g`) its own
// clone under -autofree when the local `b` is dropped as a whole, as a struct with an option
// field or its own free() is. Nothing frees `b` without the fields moved out of it, so the
// copy must not share their storage.
fn (mut tc TypeChecker) ownership_clone_field_of_dropped_local(expr_id flat.NodeId, id flat.NodeId, source_name string) bool {
	if !tc.autofree_mode || !tc.valid_node_id(id) || tc.ownership_cur_fn_is_manualfree()
		|| tc.ownership_expr_is_returned_value(id) {
		return false
	}
	// `?T(b.f)` wraps the field in an option, which is copied as the field would be.
	node := tc.a.nodes[int(id)]
	if node.kind == .cast_expr && node.children_count > 0
		&& unalias_type(tc.resolve_type(id)) is OptionType {
		value_id := tc.ownership_unwrap_expr(tc.a.child(&node, 0))
		if !tc.valid_node_id(value_id) || value_id == id
			|| !tc.ownership_clone_field_of_dropped_local(value_id, value_id, tc.ownership_expr_ident_name(value_id)) {
			return false
		}
		mut st := tc.ownership_state()
		st.borrowed_projection_actions.delete(int(value_id))
		st.borrowed_projection_actions[int(expr_id)] = .clone_value
		st.borrowed_projection_actions[int(id)] = .clone_value
		return true
	}
	if !source_name.contains('.') || source_name.starts_with('.') {
		return false
	}
	root := source_name.all_before('.').all_before('[')
	mut st := tc.ownership_state()
	if tc.a.nodes[int(id)].kind != .selector {
		return false
	}
	mut root_type := u32(0)
	if root in st.owned_vars {
		root_type = st.owned_var_types.type_id(root) or { return false }
	} else {
		// A local that borrows its value, such as `v` in `if v := opt`, leaves the field
		// with the owner that frees it, so the field is copied too.
		if !tc.name_has_local_binding(root) || tc.ident_is_global_binding(root) {
			return false
		}
		mut base := id
		for tc.valid_node_id(base) && tc.a.nodes[int(base)].kind == .selector {
			base_node := tc.a.nodes[int(base)]
			if base_node.children_count == 0 {
				return false
			}
			base = tc.ownership_unwrap_expr(tc.a.child(&base_node, 0))
		}
		if !tc.valid_node_id(base) || tc.a.nodes[int(base)].kind != .ident
			|| tc.ownership_expr_ident_name(base) != root {
			return false
		}
		root_type = tc.resolve_type(base).source_type_id()
	}
	// A sum type is always dropped whole: nothing moves out of its variant. An owned
	// local struct without a drop target of its own still destroys its owning fields
	// one by one, including the field that a plain copy would share.
	if _ := tc.ownership_drop_target_for_type_name(root_type) {
	} else if unalias_type(tc.parse_type(root_type)) !is SumType
		&& !(root in st.owned_vars
			&& tc.ownership_type_requires_destruction(tc.parse_type(root_type))) {
		return false
	}
	typ := tc.resolve_type(id)
	if !tc.ownership_type_requires_destruction(typ) {
		return false
	}
	// A sum with a pointer variant carries a loan that moves with it. The field of an
	// owned local can't move, because the local still drops it, so it is cloned (the
	// clone copies an owned pointer variant and shares a borrowed one), as for
	// `a := b.f` (see ownership_clone_autofree_owned_field_read).
	mut seen := map[u32]bool{}
	if root !in st.owned_vars && tc.ownership_owned_storage_contains_pointer_sum(typ, 0, mut seen) {
		return false
	}
	// A structural copy cannot duplicate handles released by a custom free method.
	// This also applies to nested resources and option payloads.
	mut resources := map[u64]bool{}
	if _ := tc.ownership_default_clone_missing_method_inner(typ, true, mut resources) {
		return false
	}
	if _ := tc.ownership_borrowed_copy_missing_clone(id, typ) {
		return false
	}
	st.borrowed_projection_actions[int(expr_id)] = .clone_value
	st.borrowed_projection_actions[int(id)] = .clone_value
	return true
}

fn (mut tc TypeChecker) ownership_mark_storage_from_expr(target_name string, expr_id flat.NodeId, target_type Type, pos flat.NodeId) bool {
	return tc.ownership_mark_storage_from_expr_with_mode(target_name, expr_id, target_type, pos, true)
}

fn (mut tc TypeChecker) ownership_mark_storage_from_expr_with_mode(target_name string, expr_id flat.NodeId, target_type Type, pos flat.NodeId, clear_unowned bool) bool {
	if !tc.valid_node_id(expr_id) {
		return false
	}
	id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(id) {
		return false
	}
	if tc.ownership_reject_sum_aggregate_store(target_name, id, target_type, pos) { return false }
	// A field can have its own storage entry while its parent still drops it.
	// Record the copy before the ordinary move consumes that entry.
	if tc.autofree_mode && tc.a.node(id).kind in [.selector, .cast_expr]
		&& tc.ownership_clone_field_of_dropped_local(expr_id, id, tc.ownership_expr_ident_name(id)) {
		tc.ownership_mark_owned(target_name, tc.resolve_type(id), pos)
		return true
	}
	if payload := tc.ownership_sum_constructor_payload(id) {
		tc.ownership_clone_dropped_local_fields_in(payload)
		// An update wrapped in a sum also transfers the inherited fields of its base.
		if tc.autofree_mode && tc.valid_node_id(payload) && tc.a.node(payload).kind == .assoc {
			tc.ownership_mark_assoc_literal_fields_with_mode(target_name, payload, pos, clear_unowned)
		}
	}
	if tc.ownership_mark_aggregate_literal_storage(target_name, id, pos, clear_unowned) {
		return true
	}
	// A field of a by-value parameter in a struct literal (also a returned one)
	// is copied, because the caller still owns and frees the parameter.
	if target_name != tc.ownership_expr_ident_name(id)
		&& tc.ownership_clone_value_param_field_store(target_name, expr_id) {
		tc.ownership_mark_owned(target_name, tc.resolve_type(id), pos)
		return true
	}
	if tc.ownership_mark_sum_borrow(target_name, id, target_type, pos) {
		return tc.ownership_sum_name_has_owner(target_name)
	}
	if tc.ownership_mark_autofree_elem_storage(target_name, expr_id, id, pos) {
		return true
	}
	tc.ownership_clone_escaping_string_view(expr_id)
	if target_name != tc.ownership_expr_ident_name(id)
		&& (tc.ownership_clone_autofree_aggregate_alias(id, target_type, target_name.contains_any('.['))
			|| tc.ownership_clone_autofree_outer_scope_string(target_name, id, target_type)) {
		tc.ownership_copy_sum_descendant_loans(target_name, tc.ownership_expr_ident_name(id), pos)
		tc.ownership_mark_owned(target_name, target_type, pos)
		return true
	}
	match tc.ownership_borrowed_projection_action(expr_id, pos) {
		.string_view {
			tc.ownership_mark_string_view(target_name, expr_id, pos)
			return false
		}
		.clone_value, .owned_value {
			tc.ownership_mark_owned(target_name, tc.resolve_type(id), pos)
			return true
		}
		.reject_copy {
			return true
		}
		.not_borrowed {}
	}
	// Storing an -autofree guard binding moves the source it borrows: the storage now
	// owns the payload, and the source doesn't free it too.
	if guard_source := tc.ownership_autofree_guard_source(tc.ownership_expr_ident_name(id)) {
		tc.ownership_move_var(guard_source, target_name, pos, false, '', false)
		tc.ownership_mark_owned(target_name, tc.resolve_type(id), pos)
		return true
	}
	node := tc.a.nodes[int(id)]
	if node.kind in [.array_literal, .array_init, .map_init, .struct_init, .assoc]
		&& tc.ownership_type_requires_destruction(target_type) {
		tc.ownership_mark_owned(target_name, target_type, pos)
		return true
	}
	borrow_name := tc.ownership_borrowed_name(id)
	if borrow_name.len > 0 {
		mut st := tc.ownership_state()
		st.owned_vars.delete(target_name)
		st.owned_var_types.delete(target_name)
		st.moved_vars.delete(target_name)
		tc.ownership_add_borrow(borrow_name, target_name, pos, false)
		return false
	}
	if tc.autofree_mode
		&& tc.ownership_mark_autofree_field_copy(target_name, expr_id, id, pos, false) {
		return true
	}
	if tc.ownership_store_clones_moved_local(target_name, expr_id, tc.ownership_expr_ident_name(id), pos) {
		return true
	}
	source_name := tc.ownership_expr_ident_name(tc.ownership_sum_wrapped_value(id, target_type))
	if source_name.len > 0 {
		if moved := tc.ownership_moved_conflict(source_name) {
			tc.ownership_report_moved(moved.name, moved.info, id)
			return false
		}
		if tc.ownership_borrowed_alias_source(source_name, false) == none
			|| tc.ownership_sum_name_has_owner(source_name) {
			_ = tc.ownership_alias_borrower(target_name, source_name, pos)
		}
	}
	if source_name.len > 0 && source_name in tc.ownership_state().owned_vars {
		if source_name != target_name && tc.ownership_clone_autofree_inner_move(id, source_name) {
			tc.ownership_mark_owned(target_name, tc.ownership_type_for_var(source_name, target_type), pos)
			return true
		}
		tc.ownership_reject_global_move(source_name, pos, target_name, false)
		descendants := tc.ownership_owned_descendant_names(source_name)
		source_type := tc.ownership_type_for_var(source_name, target_type)
		if tc.ownership_move_var_result(source_name, target_name, pos, false, '', true) {
			storage_type := if unalias_type(target_type) is SumType {
				target_type
			} else {
				source_type
			}
			tc.ownership_mark_owned(target_name, storage_type, pos)
			if source_name != target_name && tc.sum_escape_has_pointer_variant(storage_type) {
				tc.ownership_release_borrower(source_name)
			}
			mut st := tc.ownership_state()
			for descendant in descendants {
				suffix := descendant[source_name.len..]
				type_name := tc.ownership_type_name_for_var(descendant)
				tc.ownership_mark_owned_name(target_name + suffix, type_name, pos)
				st.owned_vars.delete(descendant)
				st.owned_var_types.delete(descendant)
				st.moved_vars.delete(descendant)
			}
		}
		return true
	}
	if source_name.len > 0 {
		moved_types := tc.ownership_move_overlapping_dynamic_storage(source_name, target_name, pos, false, '', true)
		if moved_types.len > 0 {
			tc.ownership_mark_owned_name(target_name, moved_types[0], pos)
			return true
		}
	}
	if tc.ownership_mark_from_conditional_expr(target_name, id, target_type, pos) {
		return true
	}
	if tc.ownership_sum_value_creates_owner(id, target_type) {
		tc.ownership_mark_owned(target_name, target_type, pos)
		return true
	}
	if tc.ownership_mark_from_call(target_name, id, pos) {
		return true
	}
	if tc.ownership_expr_creates_owned_value(id) || tc.ownership_expr_is_owned_clone_call(id)
		|| tc.ownership_type_is_owned(tc.resolve_type(id)) {
		tc.ownership_mark_owned(target_name, tc.resolve_type(id), pos)
		return true
	}
	return false
}

// A cloned aggregate still copies the pointers held by its sum fields. Keep the
// loans of those descendants on the clone, so a shorter-lived pointee is still checked.
fn (mut tc TypeChecker) ownership_copy_sum_descendant_loans(lhs_name string, rhs_name string, pos flat.NodeId) {
	if lhs_name == '' || rhs_name == '' {
		return
	}
	root := rhs_name.all_before('.').all_before('[')
	root_type := tc.cur_scope.lookup_id(flat.source_type_id(root)) or { return }
	source_type := tc.returned_receiver_projection_type(root_type, rhs_name[root.len..]) or { return }
	mut loans := []OwnershipBorrowerSnapshot{}
	for var_name, borrows in tc.ownership_state().borrowed_vars {
		for borrow in borrows {
			if borrow.borrower == rhs_name
				|| !ownership_storage_key_is_descendant(borrow.borrower, rhs_name) {
				continue
			}
			projected := tc.returned_receiver_projection_type(source_type, borrow.borrower[rhs_name.len..]) or { continue }
			if tc.sum_escape_has_pointer_variant(projected) {
				loans << OwnershipBorrowerSnapshot{
					var_name: var_name
					borrow:   borrow
				}
			}
		}
	}
	for loan in loans {
		tc.ownership_add_borrow(loan.var_name, lhs_name + loan.borrow.borrower[rhs_name.len..], pos, loan.borrow.is_mut)
	}
}

// ownership_mark_autofree_field_copy stores a copy of a variable that this function
// doesn't own (a borrowed parameter, or a local that borrows its value) in a field under
// -autofree. Autofree keeps V1's aliasing semantics (see ownership_report_moved): the
// variable is still used, and freed, by its owner after this, so the field must not
// share its storage. An owned local moves as usual, unless `copy_owned` is set, and a
// global keeps its own storage.
fn (mut tc TypeChecker) ownership_mark_autofree_field_copy(target_name string, expr_id flat.NodeId, clean_id flat.NodeId, pos flat.NodeId, copy_owned bool) bool {
	if !tc.ownership_request_autofree_field_copy(expr_id, clean_id, copy_owned) {
		return false
	}
	tc.ownership_mark_owned(target_name, tc.resolve_type(clean_id), pos)
	return true
}

// ownership_request_autofree_field_copy makes a read of the local `clean_id` copy its value.
fn (mut tc TypeChecker) ownership_request_autofree_field_copy(expr_id flat.NodeId, clean_id flat.NodeId, copy_owned bool) bool {
	if !tc.valid_node_id(clean_id) || tc.a.nodes[int(clean_id)].kind != .ident
		|| tc.ownership_cur_fn_is_manualfree() {
		return false
	}
	name := tc.ownership_expr_ident_name(clean_id)
	if name.len == 0 || name.contains_any('.[')
		|| (!copy_owned && name in tc.ownership_state().owned_vars)
		|| !tc.name_has_local_binding(name) || tc.ident_is_global_binding(name) {
		return false
	}
	typ := tc.resolve_type(clean_id)
	if !tc.ownership_type_requires_destruction(typ) {
		return false
	}
	// A sum with a pointer variant, even nested in the value, carries a loan that
	// must move with it rather than be cloned.
	mut seen := map[u32]bool{}
	if tc.ownership_owned_storage_contains_pointer_sum(typ, 0, mut seen) {
		return false
	}
	if _ := tc.ownership_borrowed_copy_missing_clone(clean_id, typ) {
		return false
	}
	mut clone_seen := map[u64]bool{}
	if _ := tc.ownership_default_clone_missing_method_inner(typ, false, mut clone_seen) {
		return false
	}
	// A type with its own `free()` that may hold a resource handle is only cloned with
	// its own `clone()`. Without one the value keeps moving, so only one of them frees it.
	seen.clear()
	if tc.ownership_type_has_handle_drop(typ, mut seen) {
		return false
	}
	mut st := tc.ownership_state()
	st.borrowed_projection_actions[int(expr_id)] = .clone_value
	st.borrowed_projection_actions[int(clean_id)] = .clone_value
	return true
}

// ownership_store_clones_moved_local stores a copy of the local `name` in `target_name` under
// -autofree when an earlier store already moved it, as in `arr << s; m[k] = s`. The local
// stays readable after that move, but the first container frees the value, so a second
// container that shares it would free it again. A container also gets a copy of one of the
// leaked_strings, which can have another name. An empty `target_name` is a target without
// a storage name, such as a field of a call result.
fn (mut tc TypeChecker) ownership_store_clones_moved_local(target_name string, expr_id flat.NodeId, name string, pos flat.NodeId) bool {
	if !tc.autofree_mode || (name !in tc.ownership_state().moved_vars
		&& ((target_name != '' && !target_name.contains_any('.['))
			|| !tc.ownership_is_leaked_string(name))) {
		return false
	}
	clean_id := tc.ownership_unwrap_expr(expr_id)
	value_id := tc.ownership_sum_constructor_payload(clean_id) or { clean_id }
	if !tc.ownership_mark_autofree_field_copy(target_name, expr_id, value_id, pos, false) {
		return false
	}
	// A sum constructor such as `Sum(s)` is lowered from the cast, which takes the copy.
	if value_id != clean_id {
		mut st := tc.ownership_state()
		st.borrowed_projection_actions[int(clean_id)] = .clone_value
		tc.ownership_mark_owned(target_name, tc.resolve_type(clean_id), pos)
	}
	return true
}

// ownership_owned_outside_loop reports whether the local `name` is owned outside a loop
// that encloses the current statement, so later iterations read it again.
fn (mut tc TypeChecker) ownership_owned_outside_loop(name string) bool {
	st := tc.ownership_state()
	for group in st.branch_groups {
		if group.is_loop && group.base.cur_fn == st.cur_fn && name in group.base.owned_vars {
			return true
		}
	}
	return false
}

// ownership_type_has_handle_drop reports whether a compiler-default clone of `typ` would
// copy a struct with its own `free()` (and no `clone()`) that may hold a resource handle
// (see ownership_drop_struct_holds_handle): the copy and the original would both release it.
fn (tc &TypeChecker) ownership_type_has_handle_drop(typ Type, mut seen map[u32]bool) bool {
	clean := unalias_type(typ)
	match clean {
		OptionType {
			return tc.ownership_type_has_handle_drop(*clean.base_type, mut seen)
		}
		ResultType {
			return tc.ownership_type_has_handle_drop(*clean.base_type, mut seen)
		}
		Array {
			return tc.ownership_type_has_handle_drop(*clean.elem_type, mut seen)
		}
		ArrayFixed {
			return tc.ownership_type_has_handle_drop(*clean.elem_type, mut seen)
		}
		Map {
			return tc.ownership_type_has_handle_drop(*clean.key_type, mut seen)
				|| tc.ownership_type_has_handle_drop(*clean.value_type, mut seen)
		}
		Struct {
			if tc.ownership_type_has_clone_method(clean) {
				return false
			}
			name_id := clean.source_type_id()
			if seen[name_id] {
				return false
			}
			seen[name_id] = true
			if !tc.named_type_implements_marker(name_id, ownership_source_iclone)
				&& tc.ownership_type_has_explicit_drop(name_id)
				&& tc.ownership_drop_struct_holds_handle(name_id) {
				return true
			}
			for field in tc.struct_fields_for_type(name_id) {
				if tc.ownership_type_requires_destruction(field.typ)
					&& tc.ownership_type_has_handle_drop(field.typ, mut seen) {
					return true
				}
			}
			return false
		}
		SumType {
			if tc.ownership_type_has_clone_method(clean) {
				return false
			}
			name_id := clean.source_type_id()
			if seen[name_id] {
				return false
			}
			seen[name_id] = true
			base := tc.sum_base_name(name_id)
			for variant_id in tc.sum_types.type_ids(base) or { return true } {
				variant_type := tc.parse_type(tc.concrete_sum_variant_name(name_id, variant_id))
				if tc.ownership_type_requires_destruction(variant_type)
					&& tc.ownership_type_has_handle_drop(variant_type, mut seen) {
					return true
				}
			}
			return false
		}
		else {
			return false
		}
	}
}

// ownership_drop_struct_holds_handle reports whether a struct with its own `free()` may
// hold a resource that a compiler-default clone can't duplicate: a pointer or an integer
// (such as a file descriptor), directly or inside a nested struct, container, option or
// sum variant, is copied as it is, so the copy and the original would release the same
// resource. A struct without an owned field (a string, array, map...) would be copied as
// it is too. Owned fields are cloned, so a struct with only those, and other plain values,
// can be cloned without its own `clone()`.
fn (tc &TypeChecker) ownership_drop_struct_holds_handle(name_id u32) bool {
	mut has_owned := false
	mut seen := map[u32]bool{}
	seen[name_id] = true
	for field in tc.struct_fields_for_type(name_id) {
		if tc.ownership_type_holds_handle(field.typ, mut seen) {
			return true
		}
		if tc.ownership_type_requires_destruction(field.typ) {
			has_owned = true
		}
	}
	return !has_owned
}

// ownership_type_holds_handle reports whether a compiler-default clone of `typ` would copy
// a value that may name a resource as it is: a pointer, an integer or a function, itself or
// inside a struct field, an element, an option or a sum variant. A nested struct or sum type
// with its own `clone()` duplicates its handles itself.
fn (tc &TypeChecker) ownership_type_holds_handle(typ Type, mut seen map[u32]bool) bool {
	clean := unalias_type(typ)
	match clean {
		Pointer, ISize, USize, FnType {
			return true
		}
		Primitive {
			return clean.props.has(.integer)
		}
		OptionType {
			return tc.ownership_type_holds_handle(*clean.base_type, mut seen)
		}
		ResultType {
			return tc.ownership_type_holds_handle(*clean.base_type, mut seen)
		}
		Array {
			return tc.ownership_type_holds_handle(*clean.elem_type, mut seen)
		}
		ArrayFixed {
			return tc.ownership_type_holds_handle(*clean.elem_type, mut seen)
		}
		Map {
			return tc.ownership_type_holds_handle(*clean.key_type, mut seen)
				|| tc.ownership_type_holds_handle(*clean.value_type, mut seen)
		}
		Struct {
			if tc.ownership_type_has_clone_method(clean) {
				return false
			}
			name_id := clean.source_type_id()
			if seen[name_id] {
				return false
			}
			seen[name_id] = true
			for field in tc.struct_fields_for_type(name_id) {
				if tc.ownership_type_holds_handle(field.typ, mut seen) {
					return true
				}
			}
			return false
		}
		SumType {
			if tc.ownership_type_has_clone_method(clean) {
				return false
			}
			name_id := clean.source_type_id()
			if seen[name_id] {
				return false
			}
			seen[name_id] = true
			base := tc.sum_base_name(name_id)
			for variant_id in tc.sum_types.type_ids(base) or { return true } {
				variant_type := tc.parse_type(tc.concrete_sum_variant_name(name_id, variant_id))
				if tc.ownership_type_holds_handle(variant_type, mut seen) {
					return true
				}
			}
			return false
		}
		else {
			return false
		}
	}
}

fn (mut tc TypeChecker) ownership_alias_borrower(lhs_name string, rhs_name string, pos flat.NodeId) bool {
	return tc.ownership_alias_storage(lhs_name, rhs_name, pos, false)
}

fn (mut tc TypeChecker) ownership_alias_storage(lhs_name string, rhs_name string, pos flat.NodeId, pointer_projection bool) bool {
	if lhs_name == '' || rhs_name == '' {
		return false
	}
	st := tc.ownership_state()
	mut aliases := []OwnershipBorrowerSnapshot{}
	mut has_direct_alias := false
	root := rhs_name.all_before('.').all_before('[')
	mut source_type := Type(Unknown{})
	if root_type := tc.cur_scope.lookup_id(flat.source_type_id(root)) {
		source_type = tc.returned_receiver_projection_type(root_type, rhs_name[root.len..]) or { Type(Unknown{}) }
	}
	for var_name, borrows in st.borrowed_vars {
		for borrow in borrows {
			if borrow.borrower == rhs_name {
				has_direct_alias = true
			} else if pointer_projection && ownership_storage_key_is_descendant(rhs_name, borrow.borrower) {
				// A projected pointer can inherit loans from several branches.
				has_direct_alias = true
				aliases << OwnershipBorrowerSnapshot{
					var_name: var_name + rhs_name[borrow.borrower.len..]
					borrow:   BorrowInfo{ borrower: rhs_name, pos: borrow.pos }
				}
				continue
			} else if ownership_storage_key_is_descendant(borrow.borrower, rhs_name) {
				projected := tc.returned_receiver_projection_type(source_type, borrow.borrower[rhs_name.len..]) or { continue }
				if !tc.sum_escape_has_pointer_variant(projected) { continue }
			} else {
				continue
			}
			aliases << OwnershipBorrowerSnapshot{
				var_name: var_name
				borrow:   borrow
			}
		}
	}
	if aliases.len == 0 {
		return false
	}
	conditional_owner := tc.ownership_sum_name_has_owner(rhs_name)
	if has_direct_alias && !conditional_owner {
		mut st_mut := tc.ownership_state()
		st_mut.owned_vars.delete(lhs_name)
		st_mut.owned_var_types.delete(lhs_name)
	}
	for alias in aliases {
		suffix := alias.borrow.borrower[rhs_name.len..]
		tc.ownership_add_borrow(alias.var_name, lhs_name + suffix, pos, alias.borrow.is_mut)
	}
	// Descendant loans follow an aggregate copy without replacing the ordinary
	// ownership transfer of its other fields or its base value.
	return has_direct_alias && !conditional_owner
}

// ownership_owns_option_string_call reports whether the locals that the call `id` is assigned to
// own its result, when only option_string_returns proves that the result is a new string. If they
// do not, `lhs_name` is one of the leaked_strings.
fn (mut tc TypeChecker) ownership_owns_option_string_call(id flat.NodeId, lhs_name string) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) || tc.a.node(clean_id).kind != .call { return false }
	mut st := tc.ownership_state()
	if st.option_string_returns.len == 0 { return false }
	prev_option_strings := st.option_strings_owned
	st.option_strings_owned = true
	is_fresh := tc.ownership_expr_is_fresh_string(clean_id)
	st.option_strings_owned = prev_option_strings
	if !is_fresh { return false }
	if tc.ownership_target_owns_option_strings(clean_id) { return true }
	st.leaked_strings['${st.cur_fn}\x01${lhs_name}'] = true
	return false
}

// ownership_is_leaked_string reports whether the local `name` is one of the leaked_strings.
fn (tc &TypeChecker) ownership_is_leaked_string(name string) bool {
	st := tc.ownership
	return st != unsafe { nil } && st.leaked_strings.len > 0
		&& st.leaked_strings['${st.cur_fn}\x01${name}']
}

// ownership_target_owns_option_strings reports whether the new strings that `?string` calls give
// to the conditional `id` belong to the locals that it is assigned to. A string freed at the end
// of its scope must have no other name by then, so each local may only have the uses that
// ownership_option_string_uses_are_safe knows. Otherwise the string leaks.
fn (tc &TypeChecker) ownership_target_owns_option_strings(id flat.NodeId) bool {
	if !tc.autofree_mode || tc.ownership == unsafe { nil }
		|| tc.ownership.option_string_returns.len == 0 {
		return false
	}
	mut target_id := tc.direct_parent_id(id)
	for tc.valid_node_id(target_id) && tc.a.node(target_id).kind in [.paren, .block, .expr_stmt,
		.if_expr, .match_branch, .match_stmt, .or_expr] {
		target_id = tc.direct_parent_id(target_id)
	}
	if !tc.valid_node_id(target_id) || tc.a.node(target_id).kind !in [.decl_assign, .assign] {
		return false
	}
	mut fn_id := target_id
	for tc.valid_node_id(fn_id) && tc.a.node(fn_id).kind !in [.fn_decl, .fn_literal, .lambda_expr] {
		fn_id = tc.direct_parent_id(fn_id)
	}
	if !tc.valid_node_id(fn_id) { return false }
	mut seen := map[string]bool{}
	return tc.ownership_option_string_targets_are_safe(fn_id, target_id, mut seen)
}

// ownership_option_string_targets_are_safe checks the uses of every local that the assignment
// `assign_id` of a string sets.
fn (tc &TypeChecker) ownership_option_string_targets_are_safe(fn_id flat.NodeId, assign_id flat.NodeId, mut seen map[string]bool) bool {
	for lhs_id in tc.multi_assign_lhs_ids(tc.a.node(assign_id)) {
		lhs := tc.a.node(lhs_id)
		// Other functions can read a global.
		if lhs.kind != .ident || tc.ident_is_global_binding(lhs.value) { return false }
		if lhs.value == '_' || seen[lhs.value] { continue }
		seen[lhs.value] = true
		if !tc.ownership_option_string_uses_are_safe(fn_id, fn_id, lhs.value, false, mut seen) {
			return false
		}
	}
	return true
}

// ownership_option_string_uses_are_safe reports whether no read of the local `name` in `id`, a
// part of the function `fn_id`, can give its storage another name that outlives it: `name` is
// only read by operators, interpolations, printing and string methods, stored in a container or
// a field that takes its own copy, or copied to a local for which the same holds. A cast,
// `unsafe`, an array `init:`, or an argument of another call can share the storage. So can the
// caller of a function that returns `name`, because it would own the result without this check.
// `is_pointer` checks the reads `*name` of a pointer to such a string instead.
fn (tc &TypeChecker) ownership_option_string_uses_are_safe(fn_id flat.NodeId, id flat.NodeId, name string, is_pointer bool, mut seen map[string]bool) bool {
	node := tc.a.node(id)
	if node.kind in [.sql_expr, .asm_stmt] { return false }
	if node.kind in [.fn_literal, .lambda_expr] && id != fn_id {
		// A closure keeps what it captures.
		return !tc.ownership_expr_mentions_name(id, name)
	}
	for i in 0 .. node.children_count {
		child_id := tc.a.child(node, i)
		if !tc.valid_node_id(child_id) { continue }
		mut read_id := child_id
		for tc.a.node(read_id).kind == .paren && tc.a.node(read_id).children_count == 1 {
			read_id = tc.a.child(tc.a.node(read_id), 0)
		}
		mut read := tc.a.node(read_id)
		if is_pointer && read.kind == .prefix && read.op == .mul && read.children_count == 1 {
			read = tc.a.child_node(read, 0)
		} else if is_pointer && read.kind == .ident && read.value == name {
			if node.kind == .decl_assign && i % 2 == 0 { continue }
			return false
		}
		if read.kind == .ident && read.value == name {
			if !tc.ownership_option_string_use_is_safe(fn_id, id, i, is_pointer, mut seen) {
				return false
			}
			continue
		}
		// Such text is an interpolation that was not split into nodes.
		if read.kind == .string_literal && read.value.contains('\${') && read.value.contains(name) {
			return false
		}
		if !tc.ownership_option_string_uses_are_safe(fn_id, child_id, name, is_pointer, mut seen) {
			return false
		}
	}
	return true
}

fn (tc &TypeChecker) ownership_option_string_use_is_safe(fn_id flat.NodeId, id flat.NodeId, idx int, is_pointer bool, mut seen map[string]bool) bool {
	node := tc.a.node(id)
	match node.kind {
		.string_interp {
			// A single part can be the result itself.
			return node.children_count > 1
		}
		.directive {
			parent := tc.a.node(tc.direct_parent_id(id))
			return node.value_text() == 'string_interp_format' && parent.kind == .string_interp
				&& parent.children_count > 1
		}
		.infix {
			if node.op == .left_shift {
				return idx == 1
					&& tc.ownership_is_string_array_storage(fn_id, tc.a.child(node, 0))
			}
			return node.op in [.plus, .eq, .ne, .lt, .gt, .le, .ge]
		}
		.in_expr {
			return true
		}
		.match_stmt {
			return idx == 0
		}
		.index {
			return idx == 0 && node.value != 'range'
		}
		.for_in_stmt {
			return idx == 2
		}
		.selector {
			if node.value == 'len' { return true }
			// A builtin method such as `s.contains(t)` gives a number or a `bool`, and
			// `s.clone()` a new string.
			call_id := tc.direct_parent_id(id)
			return tc.a.node(call_id).kind == .call && tc.a.child(tc.a.node(call_id), 0) == id
				&& tc.ownership_fn_declared_in_builtin('string.${node.value}')
				&& (node.value == 'clone' || tc.resolve_type(call_id) is Primitive)
		}
		.call {
			callee := tc.a.child_node(node, 0)
			if callee.kind == .ident {
				return idx > 0 && callee.value in ['println', 'print', 'eprintln', 'eprint']
					&& tc.ownership_call_is_builtin(id, callee.value)
			}
			return idx > 0 && callee.kind == .selector && callee.value in ['insert', 'prepend']
				&& callee.children_count > 0
				&& tc.ownership_is_string_array_storage(fn_id, tc.a.child(callee, 0))
		}
		.array_literal, .field_init {
			// The new array or struct has its own copy of `s` in `x := [s]` and `x := T{ f: s }`.
			mut value_id := id
			if node.kind == .field_init {
				value_id = tc.direct_parent_id(id)
				value := tc.a.node(value_id)
				if value.kind != .struct_init { return false }
				struct_type := unalias_type(tc.resolve_type(value_id))
				if struct_type !is Struct { return false }
				field_type := tc.struct_field_type(struct_type.source_type_id(), node.value) or {
					return false
				}
				if field_type !is String { return false }
			} else if !tc.ownership_is_string_array_storage(fn_id, id) {
				return false
			}
			return tc.a.node(tc.direct_parent_id(value_id)).kind == .decl_assign
		}
		.decl_assign, .assign, .selector_assign, .index_assign {
			if is_pointer { return false }
			lhs_ids := tc.multi_assign_lhs_ids(node)
			if tc.a.child(node, idx) in lhs_ids { return true }
			if node.kind != .decl_assign && node.op !in [.assign, .plus_assign] { return false }
			lhs := tc.a.node(lhs_ids[0])
			if lhs_ids.len == 1 && lhs.kind in [.selector, .index] {
				return tc.resolve_type(lhs_ids[0]) is String || (lhs.kind == .index
					&& tc.ownership_is_string_array_storage(fn_id, tc.a.child(lhs, 0)))
			}
			return tc.ownership_option_string_targets_are_safe(fn_id, id, mut seen)
		}
		.prefix {
			// `p := &s`, where `p` is only read as `*p`.
			if is_pointer || node.op != .amp { return false }
			decl := tc.a.node(tc.direct_parent_id(id))
			if decl.kind != .decl_assign || decl.children_count != 2 { return false }
			pointer := tc.a.child_node(decl, 0)
			return pointer.kind == .ident && !pointer.is_mut
				&& tc.ownership_option_string_uses_are_safe(fn_id, fn_id, pointer.value, true, mut
					seen)
		}
		else {
			return false
		}
	}
}

// ownership_type_is_string_array reports whether `id` is a `[]string`. An alias of that type, or
// of its elements, does not take a copy of a string that is added to it.
fn (tc &TypeChecker) ownership_type_is_string_array(id flat.NodeId) bool {
	typ := tc.resolve_type(id)
	return typ is Array && typ.elem_type is String
}

// ownership_is_string_array_storage reports whether `id` is a `[]string`, like
// ownership_type_is_string_array. It also accepts a local of `fn_id` whose declaration was not
// checked yet, when every declaration of its name has such a value, and a literal that starts
// with a string local of that kind.
fn (tc &TypeChecker) ownership_is_string_array_storage(fn_id flat.NodeId, id flat.NodeId) bool {
	if tc.ownership_type_is_string_array(id) { return true }
	node := tc.a.node(id)
	if node.kind == .array_literal && node.children_count > 0 {
		return tc.ownership_later_local_has_type(fn_id, tc.a.child(node, 0), false)
	}
	return tc.ownership_later_local_has_type(fn_id, id, true)
}

// ownership_later_local_has_type reports whether `id` names a local of `fn_id` without a known
// type whose declarations all have a `[]string` value, or a `string` one without `is_array`.
fn (tc &TypeChecker) ownership_later_local_has_type(fn_id flat.NodeId, id flat.NodeId, is_array bool) bool {
	node := tc.a.node(id)
	if node.kind != .ident || tc.resolve_type(id) !is Unknown { return false }
	declared, all_match := tc.ownership_local_decl_types(fn_id, node.value, is_array)
	return declared && all_match
}

// ownership_local_decl_types reports whether `id` has a declaration `name := ...`, and whether
// every one of them has a value of the type that ownership_later_local_has_type wants.
fn (tc &TypeChecker) ownership_local_decl_types(id flat.NodeId, name string, is_array bool) (bool, bool) {
	node := tc.a.node(id)
	if node.kind == .decl_assign {
		lhs_ids := tc.multi_assign_lhs_ids(node)
		for i, lhs_id in lhs_ids {
			lhs := tc.a.node(lhs_id)
			if lhs.kind != .ident || lhs.value != name { continue }
			// `x, y := f()` has fewer values than names.
			if node.children_count != 2 * lhs_ids.len { return true, false }
			value_id := tc.a.child(node, 2 * i + 1)
			return true, if is_array {
				tc.ownership_type_is_string_array(value_id)
			} else {
				tc.resolve_type(value_id) is String
			}
		}
	}
	mut declared := false
	for i in 0 .. node.children_count {
		child_id := tc.a.child(node, i)
		if !tc.valid_node_id(child_id) { continue }
		child_declared, all_match := tc.ownership_local_decl_types(child_id, name, is_array)
		if !all_match { return true, false }
		declared = declared || child_declared
	}
	return declared, true
}

fn (mut tc TypeChecker) ownership_mark_from_conditional_expr(lhs_name string, rhs_id flat.NodeId, lhs_type Type, pos flat.NodeId) bool {
	cond_id := tc.ownership_sum_wrapped_value(rhs_id, lhs_type)
	if !tc.valid_node_id(cond_id) {
		return false
	}
	node := tc.a.nodes[int(cond_id)]
	if node.kind !in [.if_expr, .match_stmt, .or_expr] {
		return false
	}
	prev_option_strings := tc.ownership_state().option_strings_owned
	tc.ownership_state().option_strings_owned = tc.ownership_target_owns_option_strings(cond_id)
	defer {
		tc.ownership_state().option_strings_owned = prev_option_strings
	}
	if tc.autofree_mode && tc.ownership_fresh_string_conditional(cond_id) {
		tc.ownership_mark_owned(lhs_name, lhs_type, pos)
		return true
	}
	if tc.autofree_mode && !tc.ownership_state().option_strings_owned
		&& tc.ownership_state().option_string_returns.len > 0 && !lhs_name.contains_any('.[') {
		mut st := tc.ownership_state()
		st.option_strings_owned = true
		if tc.ownership_fresh_string_conditional(cond_id) {
			st.leaked_strings['${st.cur_fn}\x01${lhs_name}'] = true
		}
		st.option_strings_owned = false
	}
	mut moved_sources := []OwnershipConditionalMoveSource{}
	prev_root := tc.ownership_state().conditional_result_root
	tc.ownership_state().conditional_result_root = cond_id
	prev_copied := tc.ownership_state().copied_conditional_result
	// `x := if c { a } else { b }; return x` returns a copy, as `x := a; return x` does.
	tc.ownership_state().copied_conditional_result = tc.autofree_mode
		&& !tc.ownership_cur_fn_is_manualfree() && !lhs_name.contains_any('.[')
		&& tc.ownership_type_requires_destruction(lhs_type)
		&& tc.ownership_local_is_returned(flat.NodeId(tc.cur_fn_node_id), lhs_name)
	mut marked := tc.ownership_collect_conditional_result(lhs_name, cond_id, lhs_type, pos, mut moved_sources)
	tc.ownership_state().copied_conditional_result = prev_copied
	tc.ownership_state().conditional_result_root = prev_root
	for move in moved_sources {
		target_name := lhs_name + move.target_suffix
		tc.ownership_reject_global_move(move.source, pos, target_name, false)
		tc.ownership_move_var(move.source, target_name, pos, false, '', true)
		tc.ownership_mark_owned(target_name, tc.ownership_type_for_var(move.source, lhs_type), pos)
		marked = true
	}
	if marked {
		if tc.ownership_type_is_owned(lhs_type) || tc.ownership_type_requires_destruction(lhs_type) {
			tc.ownership_mark_owned(lhs_name, lhs_type, pos)
		} else {
			mut st := tc.ownership_state()
			st.owned_vars.delete(lhs_name)
			st.owned_var_types.delete(lhs_name)
			marked = false
		}
	}
	tc.ownership_flush_value_branch_moves()
	return marked
}

fn (mut tc TypeChecker) ownership_collect_conditional_result(lhs_name string, if_id flat.NodeId, lhs_type Type, pos flat.NodeId, mut moved_sources []OwnershipConditionalMoveSource) bool {
	if !tc.valid_node_id(if_id) {
		return false
	}
	if tc.autofree_mode && tc.a.nodes[int(if_id)].kind in [.if_expr, .match_stmt]
		&& tc.ownership_conditional_has_uncopied_param_branch(if_id, 0) {
		// One branch can yield a borrowed argument that cannot get a copy, so the whole
		// result stays a borrow, even when another branch yields a fresh value (a leak).
		return false
	}
	if tc.autofree_mode && tc.a.nodes[int(if_id)].kind in [.if_expr, .match_stmt]
		&& !tc.ownership_state().copied_conditional_result
		&& tc.ownership_conditional_branches_only_borrow(if_id, lhs_name.contains_any('.['), 0) {
		// No branch makes the result an owner, so it stays a borrow and a branch that
		// yields a name the function doesn't own needs no copy.
		tc.ownership_state().borrowed_branch_depth++
		marked := tc.ownership_collect_conditional_branches(lhs_name, if_id, lhs_type, pos, mut
			moved_sources)
		tc.ownership_state().borrowed_branch_depth--
		return marked
	}
	return tc.ownership_collect_conditional_branches(lhs_name, if_id, lhs_type, pos, mut
		moved_sources)
}

fn (mut tc TypeChecker) ownership_collect_conditional_branches(lhs_name string, if_id flat.NodeId, lhs_type Type, pos flat.NodeId, mut moved_sources []OwnershipConditionalMoveSource) bool {
	node := tc.a.nodes[int(if_id)]
	match node.kind {
		.if_expr {
			mut marked := false
			if node.children_count > 1 {
				then_tail := tc.branch_tail_expr_id(tc.a.child(&node, 1))
				if tc.ownership_collect_expr_result(lhs_name, then_tail, lhs_type, pos, mut moved_sources) {
					marked = true
				}
			}
			if node.children_count > 2 {
				else_id := tc.a.child(&node, 2)
				if tc.valid_node_id(else_id) && tc.a.nodes[int(else_id)].kind == .if_expr {
					if tc.ownership_collect_conditional_result(lhs_name, else_id, lhs_type, pos, mut moved_sources) {
						marked = true
					}
				} else {
					else_tail := tc.branch_tail_expr_id(else_id)
					if tc.ownership_collect_expr_result(lhs_name, else_tail, lhs_type, pos, mut moved_sources) {
						marked = true
					}
				}
			}
			return marked
		}
		.match_stmt {
			mut marked := false
			for i in 1 .. node.children_count {
				branch_id := tc.a.child(&node, i)
				if !tc.valid_node_id(branch_id) {
					continue
				}
				if tc.a.nodes[int(branch_id)].kind != .match_branch {
					continue
				}
				tail := tc.branch_tail_expr_id(branch_id)
				if tc.ownership_collect_expr_result(lhs_name, tail, lhs_type, pos, mut moved_sources) {
					marked = true
				}
			}
			return marked
		}
		.or_expr {
			if node.children_count == 0 {
				return false
			}
			source := tc.a.child(&node, 0)
			tc.ownership_note_borrowed_interface_unwrap(source)
			// A call that can return a borrowed argument whose value has no copy leaves the
			// local a borrow, so the local never frees the caller's storage.
			if tc.ownership_unwrapped_call_returns_uncopied_param(source) {
				return false
			}
			// A call that returns its argument gets the same copy of the unwrapped value as
			// a plain call result, so the local does not share the argument's storage.
			prev_unwrapped_call := tc.ownership_state().unwrapped_call_id
			tc.ownership_state().unwrapped_call_id = tc.ownership_unwrap_expr(source)
			mut marked := tc.ownership_collect_expr_result(lhs_name, source, lhs_type, pos, mut moved_sources)
			tc.ownership_state().unwrapped_call_id = prev_unwrapped_call
			if node.children_count < 2 || node.value in ['!', '?'] { return marked }
			tail := tc.branch_tail_expr_id(tc.a.child(&node, 1))
			if tc.ownership_collect_expr_result(lhs_name, tail, lhs_type, pos, mut moved_sources) {
				marked = true
			}
			return marked
		}
		else {}
	}

	return tc.ownership_collect_expr_result(lhs_name, if_id, lhs_type, pos, mut moved_sources)
}

// ownership_local_is_returned reports whether a `return` in the subtree `id` yields the local
// `name` itself, directly or from a branch of an `if`, `match` or `or` expression.
fn (tc &TypeChecker) ownership_local_is_returned(id flat.NodeId, name string) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	for i in 0 .. node.children_count {
		child_id := tc.a.child(node, i)
		if (node.kind == .return_stmt && tc.ownership_value_can_be_name(child_id, name, 0))
			|| tc.ownership_local_is_returned(child_id, name) {
			return true
		}
	}
	return false
}

// ownership_value_can_be_name reports whether the expression `id` yields the local `name`
// itself on some path.
fn (tc &TypeChecker) ownership_value_can_be_name(id flat.NodeId, name string, depth int) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if depth > 32 || !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.node(clean_id)
	match node.kind {
		.ident {
			return node.value == name
		}
		.block {
			return tc.ownership_value_can_be_name(tc.branch_tail_expr_id(clean_id), name, depth + 1)
		}
		.if_expr, .match_stmt, .or_expr {
			first := if node.kind == .or_expr { 0 } else { 1 }
			for i in first .. node.children_count {
				if tc.ownership_value_can_be_name(tc.branch_tail_expr_id(tc.a.child(node, i)), name,
					depth + 1) {
					return true
				}
			}
			return false
		}
		else {
			return false
		}
	}
}

// ownership_conditional_has_uncopied_param_branch reports whether any branch of the `if` or
// `match` `id`, including nested conditionals, yields an unwrapped call that can return a
// borrowed argument without a copy.
fn (mut tc TypeChecker) ownership_conditional_has_uncopied_param_branch(id flat.NodeId, depth int) bool {
	if depth > 32 || !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.if_expr {
			if node.children_count > 1
				&& tc.ownership_conditional_has_uncopied_param_branch(tc.branch_tail_expr_id(tc.a.child(&node, 1)), depth + 1) {
				return true
			}
			if node.children_count > 2 {
				else_id := tc.a.child(&node, 2)
				if tc.valid_node_id(else_id) && tc.a.nodes[int(else_id)].kind == .if_expr {
					return tc.ownership_conditional_has_uncopied_param_branch(else_id, depth + 1)
				}
				return tc.ownership_conditional_has_uncopied_param_branch(tc.branch_tail_expr_id(else_id), depth + 1)
			}
		}
		.match_stmt {
			for i in 1 .. node.children_count {
				branch_id := tc.a.child(&node, i)
				if !tc.valid_node_id(branch_id) || tc.a.nodes[int(branch_id)].kind != .match_branch {
					continue
				}
				if tc.ownership_conditional_has_uncopied_param_branch(tc.branch_tail_expr_id(branch_id), depth + 1) {
					return true
				}
			}
		}
		.or_expr {
			if node.children_count > 0 {
				return tc.ownership_unwrapped_call_returns_uncopied_param(tc.a.child(&node, 0))
			}
		}
		else {}
	}
	return false
}

// ownership_unwrapped_call_returns_uncopied_param reports whether the `!`, `?` or `or {}`
// source `id` is an -autofree call that can return one of its arguments, when the
// success type has a custom free() but no clone(), so it cannot get a copy.
fn (mut tc TypeChecker) ownership_unwrapped_call_returns_uncopied_param(id flat.NodeId) bool {
	if !tc.autofree_mode {
		return false
	}
	call_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(call_id) || tc.a.nodes[int(call_id)].kind != .call {
		return false
	}
	fn_name := tc.ownership_call_name(call_id)
	params := tc.ownership_state().ownership_fn_returns_param[fn_name] or { return false }
	typ := sum_escape_success_type(tc.resolve_type(call_id))
	// Pointer sums carry a runtime owner flag, so a borrowed alternative does not
	// prevent cleanup of a fresh payload on the success path.
	if !tc.ownership_type_requires_destruction(typ) || tc.sum_escape_has_pointer_variant(typ) {
		return false
	}
	if (tc.ownership_drop_target_for_type_name(typ.source_type_id()) == none
		|| tc.ownership_custom_drops_have_clone(typ))
		&& tc.ownership_borrowed_copy_missing_clone(call_id, typ) == none {
		return false
	}
	// Any argument the call can return keeps the local a borrow: an owned local of the
	// caller still frees its own storage, and a nested call or other expression may
	// return storage the caller does not own.
	node := tc.a.nodes[int(call_id)]
	for param_idx in params {
		if _ := tc.ownership_call_arg_for_return_param(call_id, node, param_idx) {
			return true
		}
	}
	return false
}

// ownership_mark_branch_index_copy makes a branch result that reads a map value or an
// array element, as in `x := if c { m[k] } else { y }`, a copy, like the same
// read in `x := m[k]` leaves the container alone. Moving it out would leave an empty value in
// the container, which a later read would get. -autofree uses it for every index branch;
// strict ownership uses it for a read through a closure capture, which the closure context
// keeps owning across calls.
fn (mut tc TypeChecker) ownership_mark_branch_index_copy(lhs_name string, expr_id flat.NodeId, id flat.NodeId, typ Type, pos flat.NodeId) bool {
	if tc.ownership_cur_fn_is_manualfree() || tc.ownership_expr_is_mutable_index_move(id, typ) {
		return false
	}
	if _ := tc.ownership_borrowed_copy_missing_clone(id, typ) {
		return false
	}
	mut seen := map[u32]bool{}
	if tc.ownership_type_has_drop_without_clone(typ, mut seen) {
		return false
	}
	mut st := tc.ownership_state()
	st.borrowed_projection_actions[int(expr_id)] = .clone_value
	st.borrowed_projection_actions[int(id)] = .clone_value
	tc.ownership_mark_owned(lhs_name, typ, pos)
	return true
}

// ownership_type_has_drop_without_clone reports whether `typ` holds, itself or in a field,
// element, option or sum variant, a struct with a custom `free()` and no compatible `clone()`.
// The default clone copies such a struct field by field, so a copy would share a resource
// like a file descriptor that both the copy's and the original's `free()` then release.
// The default clone check allows these under -autofree, so a copy that keeps the original
// alive must check them itself.
fn (tc &TypeChecker) ownership_type_has_drop_without_clone(typ Type, mut seen map[u32]bool) bool {
	match typ {
		Alias {
			return tc.ownership_type_has_drop_without_clone(typ.base_type, mut seen)
		}
		OptionType {
			return tc.ownership_type_has_drop_without_clone(typ.base_type, mut seen)
		}
		ResultType {
			return tc.ownership_type_has_drop_without_clone(typ.base_type, mut seen)
		}
		Array {
			return tc.ownership_type_has_drop_without_clone(typ.elem_type, mut seen)
		}
		ArrayFixed {
			return tc.ownership_type_has_drop_without_clone(typ.elem_type, mut seen)
		}
		Map {
			return tc.ownership_type_has_drop_without_clone(typ.key_type, mut seen)
				|| tc.ownership_type_has_drop_without_clone(typ.value_type, mut seen)
		}
		Struct {
			if tc.ownership_type_has_clone_method(typ) {
				return false
			}
			name_id := typ.source_type_id()
			if tc.ownership_type_has_explicit_drop(name_id) {
				return true
			}
			if seen[name_id] {
				return false
			}
			seen[name_id] = true
			for field in tc.struct_fields_for_type(name_id) {
				if tc.ownership_type_requires_destruction(field.typ)
					&& tc.ownership_type_has_drop_without_clone(field.typ, mut seen) {
					return true
				}
			}
			return false
		}
		SumType {
			if tc.ownership_type_has_clone_method(typ) {
				return false
			}
			name_id := typ.source_type_id()
			if seen[name_id] {
				return false
			}
			seen[name_id] = true
			base := tc.sum_base_name(name_id)
			for variant_id in tc.sum_types.type_ids(base) or { return true } {
				variant_type := tc.parse_type(tc.concrete_sum_variant_name(name_id, variant_id))
				if tc.ownership_type_requires_destruction(variant_type)
					&& tc.ownership_type_has_drop_without_clone(variant_type, mut seen) {
					return true
				}
			}
			return false
		}
		else {
			return false
		}
	}
}

// An or expression copies only the successful interface payload. Its concrete
// implementation must be safe to clone even when the source remains live.
fn (mut tc TypeChecker) ownership_note_borrowed_interface_unwrap(source flat.NodeId) {
	id := tc.ownership_unwrap_expr(source)
	if !tc.valid_node_id(id) || tc.a.nodes[int(id)].kind != .selector { return }
	opt := unalias_type(tc.resolve_type(id))
	if opt !is OptionType { return }
	iface := unalias_type(opt.base_type)
	if iface !is Interface || !tc.ownership_expr_borrows_storage(id) { return }
	iface_id := iface.source_type_id()
	if iface_id in [ownership_source_ierror, ownership_source_builtin_ierror] { return }
	impls := tc.interface_impl_names(iface_id)
	if impls.len == 0 { return }
	mut seen := map[u64]bool{}
	for impl in impls {
		if _ := tc.ownership_default_clone_missing_method_inner(tc.parse_type(impl), true, mut seen) {
			return
		}
	}
	tc.ownership_state().borrowed_projection_actions[int(id)] = .clone_value
}

fn (mut tc TypeChecker) ownership_collect_expr_result(lhs_name string, expr_id flat.NodeId, lhs_type Type, pos flat.NodeId, mut moved_sources []OwnershipConditionalMoveSource) bool {
	if !tc.valid_node_id(expr_id) {
		return false
	}
	// Only propagate ownership from a branch when the conditional expression's
	// final type can itself own storage. In particular, `result_call() or { 0 }`
	// has a plain scalar result even though the call's intermediate `!T` value
	// requires destruction.
	if !tc.ownership_type_is_owned(lhs_type) && !tc.ownership_type_requires_destruction(lhs_type) {
		if unalias_type(lhs_type) is Struct {
			id := tc.ownership_sum_wrapped_value(expr_id, lhs_type)
			if tc.valid_node_id(id) {
				node := tc.a.nodes[int(id)]
				if node.kind == .call {
					_ = tc.ownership_mark_return_param_descendants_from_call(lhs_name, id, node,
						tc.ownership_call_name(id), 0, pos)
				} else if node.kind in [.if_expr, .match_stmt, .or_expr] {
					_ = tc.ownership_collect_conditional_result(lhs_name, id, lhs_type, pos, mut moved_sources)
				}
			}
		}
		return false
	}
	id := tc.ownership_sum_wrapped_value(expr_id, lhs_type)
	if !tc.valid_node_id(id) {
		return false
	}
	match tc.ownership_borrowed_projection_action(expr_id, pos) {
		.string_view {
			tc.ownership_mark_string_view(lhs_name, expr_id, pos)
			return false
		}
		.clone_value, .owned_value {
			tc.ownership_mark_owned(lhs_name, tc.resolve_type(id), pos)
			return true
		}
		.reject_copy {
			return true
		}
		.not_borrowed {}
	}
	node := tc.a.nodes[int(id)]
	if node.kind in [.if_expr, .match_stmt, .or_expr] {
		return tc.ownership_collect_conditional_result(lhs_name, id, lhs_type, pos, mut moved_sources)
	}
	if tc.ownership_mark_aggregate_literal_storage(lhs_name, id, pos, false) {
		return true
	}
	// A branch yielding `b.f` of a local `b` that is dropped as a whole gives the result
	// a copy, as `x := b.f` does.
	if tc.ownership_clone_field_of_dropped_local(expr_id, id, tc.ownership_expr_ident_name(id)) {
		tc.ownership_mark_owned(lhs_name, tc.resolve_type(id), pos)
		return true
	}

	name := tc.ownership_expr_ident_name(id)
	if name.len > 0 {
		source_type := tc.resolve_type(id)
		if node.kind == .index && tc.ownership_name_is_closure_capture(name)
			&& tc.ownership_type_requires_destruction(source_type)
			&& tc.ownership_mark_branch_index_copy(lhs_name, expr_id, id, source_type, pos) {
			// The capture keeps the entry: the closure context owns it across calls,
			// so this invocation must not also move or drop it.
			tc.ownership_clear_temp_storage(name)
			return true
		}
		if (name in tc.ownership_state().owned_vars
			|| tc.ownership_owned_descendant_names(name).len > 0)
			&& tc.ownership_clone_autofree_owned_field_read(expr_id, name, lhs_type) {
			tc.ownership_mark_owned(lhs_name, tc.resolve_type(id), pos)
			return true
		}
		// A local that only some branches yield stays the owner on the other paths. Under
		// `-autofree` its branch gives the result a copy, so the local is still dropped
		// after the paths join.
		if tc.autofree_mode && !tc.ownership_cur_fn_is_manualfree() && node.kind == .ident
			&& name in tc.ownership_state().owned_vars
			&& !tc.ownership_conditional_yields_name(tc.ownership_state().conditional_result_root,
				name, 0) && !tc.ownership_type_has_uncloned_drop(source_type)
			&& tc.ownership_autofree_clone_branch_name(expr_id, id, source_type) {
			tc.ownership_mark_owned(lhs_name, source_type, pos)
			return true
		}
		// A by-value parameter that another call filled with owned fields still belongs to a
		// caller that keeps using its argument, so its fields are copied rather than moved.
		if tc.autofree_mode && name !in tc.ownership_state().owned_vars
			&& (tc.ownership_reads_visible_value_parameter(id)
				|| (node.kind == .selector && tc.ownership_expr_projects_value_param(id)))
			&& tc.ownership_autofree_clone_branch_name(expr_id, id, source_type) {
			tc.ownership_mark_owned(lhs_name, source_type, pos)
			return true
		}
		if tc.ownership_collect_named_conditional_move_sources(name, mut moved_sources) {
			return true
		}
		if node.kind == .index && tc.ownership_type_requires_destruction(source_type) {
			if tc.autofree_mode && tc.ownership_mark_branch_index_copy(lhs_name, expr_id,
				id, source_type, pos) {
				return true
			}
			tc.ownership_mark_owned(name, source_type, pos)
			ownership_add_conditional_move_source(mut moved_sources, name, '')
			return true
		}
		// Under `-autofree` a branch that yields a parameter (or a field of a by-value
		// parameter) or another name the function doesn't own gives the result its own
		// copy, so dropping the result doesn't free the caller's value.
		if tc.autofree_mode && (node.kind == .ident
			|| (node.kind == .selector && tc.ownership_expr_projects_value_param(id)))
			&& tc.ownership_autofree_clone_branch_name(expr_id, id, source_type) {
			tc.ownership_mark_owned(lhs_name, source_type, pos)
			return true
		}
		if tc.ownership_store_clones_moved_local(lhs_name, expr_id, name, pos) {
			return true
		}
	}
	if tc.ownership_sum_value_creates_owner(id, lhs_type) {
		tc.ownership_mark_owned(lhs_name, lhs_type, pos)
		return true
	}
	if tc.ownership_mark_from_call(lhs_name, id, pos) {
		return true
	}
	result_type := if tc.sum_escape_has_pointer_variant(lhs_type) {
		sum_escape_success_type(tc.resolve_type(id))
	} else {
		tc.resolve_type(id)
	}
	if tc.ownership_expr_creates_owned_value(id) || tc.ownership_expr_is_owned_clone_call(id)
		|| tc.ownership_type_is_owned(result_type) {
		tc.ownership_mark_owned(lhs_name, result_type, pos)
		return true
	}
	return false
}

// ownership_conditional_branches_only_borrow reports whether every branch of the `if` or
// `match` expression `id`, including nested ones, yields a literal or a plain name that the
// function doesn't own, as in `if flag { text } else { "literal" }`. Such a result is never
// an owner, so -autofree doesn't need to copy a borrowed branch value into it.
fn (tc &TypeChecker) ownership_conditional_branches_only_borrow(id flat.NodeId, is_store bool, depth int) bool {
	if depth > 16 || !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.if_expr {
			if node.children_count < 3 {
				return false
			}
			then_tail := tc.branch_tail_expr_id(tc.a.child(&node, 1))
			else_id := tc.a.child(&node, 2)
			else_tail := if tc.valid_node_id(else_id) && tc.a.nodes[int(else_id)].kind == .if_expr {
				else_id
			} else {
				tc.branch_tail_expr_id(else_id)
			}
			return tc.ownership_conditional_branches_only_borrow(then_tail, is_store, depth + 1)
				&& tc.ownership_conditional_branches_only_borrow(else_tail, is_store, depth + 1)
		}
		.match_stmt {
			mut branches := 0
			for i in 1 .. node.children_count {
				branch_id := tc.a.child(&node, i)
				if !tc.valid_node_id(branch_id) || tc.a.nodes[int(branch_id)].kind != .match_branch {
					continue
				}
				branches++
				if !tc.ownership_conditional_branches_only_borrow(tc.branch_tail_expr_id(branch_id), is_store,
					depth + 1) {
					return false
				}
			}
			return branches > 0
		}
		.paren {
			return node.children_count == 1
				&& tc.ownership_conditional_branches_only_borrow(tc.a.child(&node, 0), is_store, depth + 1)
		}
		.string_literal {
			return true
		}
		.ident {
			name := node.value
			if name.len == 0 || name == '_' {
				return false
			}
			st := tc.ownership
			if st == unsafe { nil } {
				return false
			}
			// A local that a container already took over is freed with that container, so
			// another container that stores this result needs its own copy.
			return name !in st.owned_vars && name !in st.moved_vars
				&& !(is_store && tc.ownership_is_leaked_string(name))
				&& tc.ownership_owned_descendant_names(name).len == 0
		}
		else {
			return false
		}
	}
}

// ownership_autofree_clone_branch_name marks the branch value at `expr_id` (`id` once
// unwrapped) to be cloned into the conditional's result. Pointer sums, types without a
// usable clone, and a type with its own `free()` but no `clone()` are left as they are.
fn (mut tc TypeChecker) ownership_autofree_clone_branch_name(expr_id flat.NodeId, id flat.NodeId, typ Type) bool {
	if tc.ownership_state().borrowed_branch_depth > 0
		|| !tc.ownership_type_requires_destruction(typ) {
		return false
	}
	mut pointer_sums := map[u32]bool{}
	if tc.ownership_owned_storage_contains_pointer_sum(typ, 0, mut pointer_sums) {
		return false
	}
	if _ := tc.ownership_borrowed_copy_missing_clone(id, typ) {
		return false
	}
	mut seen := map[u64]bool{}
	if _ := tc.ownership_default_clone_missing_method_inner(typ, true, mut seen) {
		return false
	}
	mut st := tc.ownership_state()
	st.borrowed_projection_actions[int(expr_id)] = .clone_value
	st.borrowed_projection_actions[int(id)] = .clone_value
	return true
}

// ownership_type_has_uncloned_drop reports whether a value of type `typ` holds a struct with
// its own `free()` and no `clone()`. A local of such a type that a branch yields is moved into
// the result rather than copied.
fn (tc &TypeChecker) ownership_type_has_uncloned_drop(typ Type) bool {
	mut handle_seen := map[u32]bool{}
	if tc.ownership_type_has_handle_drop(typ, mut handle_seen) {
		return true
	}
	mut drop_seen := map[u32]bool{}
	return tc.ownership_type_drop_without_clone(typ, mut drop_seen) != none
}

// ownership_conditional_yields_name reports whether every branch of the `if`, `match` or
// `or` expression `id`, including nested ones, yields the local `name` itself.
fn (tc &TypeChecker) ownership_conditional_yields_name(id flat.NodeId, name string, depth int) bool {
	if depth > 32 || !tc.valid_node_id(id) {
		return false
	}
	clean_id := tc.ownership_unwrap_expr(id)
	node := tc.a.nodes[int(clean_id)]
	match node.kind {
		.if_expr {
			if node.children_count < 3 {
				return false
			}
			else_id := tc.a.child(&node, 2)
			else_tail := if tc.valid_node_id(else_id) && tc.a.nodes[int(else_id)].kind == .if_expr {
				else_id
			} else {
				tc.branch_tail_expr_id(else_id)
			}
			return tc.ownership_conditional_yields_name(tc.branch_tail_expr_id(tc.a.child(&node, 1)),
				name, depth + 1) && tc.ownership_conditional_yields_name(else_tail, name, depth + 1)
		}
		.match_stmt {
			mut branches := 0
			for i in 1 .. node.children_count {
				branch_id := tc.a.child(&node, i)
				if !tc.valid_node_id(branch_id) || tc.a.nodes[int(branch_id)].kind != .match_branch {
					continue
				}
				branches++
				if !tc.ownership_conditional_yields_name(tc.branch_tail_expr_id(branch_id), name,
					depth + 1) {
					return false
				}
			}
			return branches > 0
		}
		.or_expr {
			if node.children_count < 2 || node.value in ['!', '?'] {
				return false
			}
			return tc.ownership_conditional_yields_name(tc.a.child(&node, 0), name, depth + 1)
				&& tc.ownership_conditional_yields_name(tc.branch_tail_expr_id(tc.a.child(&node, 1)),
					name, depth + 1)
		}
		.ident {
			return node.value == name
		}
		else {
			return false
		}
	}
}

fn (mut tc TypeChecker) ownership_collect_named_conditional_move_sources(name string, mut moved_sources []OwnershipConditionalMoveSource) bool {
	if name == '' {
		return false
	}
	mut marked := false
	if name in tc.ownership_state().owned_vars {
		ownership_add_conditional_move_source(mut moved_sources, name, '')
		marked = true
	}
	for owned_name in tc.ownership_owned_descendant_names(name) {
		ownership_add_conditional_move_source(mut moved_sources, owned_name, owned_name[name.len..])
		marked = true
	}
	return marked
}

fn ownership_add_conditional_move_source(mut moved_sources []OwnershipConditionalMoveSource, source string, target_suffix string) {
	if source == '' {
		return
	}
	for moved in moved_sources {
		if moved.source == source && moved.target_suffix == target_suffix {
			return
		}
	}
	moved_sources << OwnershipConditionalMoveSource{
		source:        source
		target_suffix: target_suffix
	}
}

fn (mut tc TypeChecker) ownership_after_collapsed_field_arg(node flat.Node, info CallInfo, arg_node flat.Node, arg_id flat.NodeId, pos flat.NodeId, call_name string, mut call_borrows []string) {
	field_name := arg_node.value
	if field_name.len == 0 || info.name.len == 0 {
		return
	}
	param_idx := tc.ownership_call_collapsed_struct_decl_param_idx(node, info)
	if param_idx < 0 {
		return
	}
	suffix := tc.ownership_collapsed_field_suffix(node, info, field_name)
	borrow_name := tc.ownership_borrowed_name(arg_id)
	if borrow_name.len > 0 {
		if moved := tc.ownership_moved_conflict(borrow_name) {
			tc.ownership_report_moved(moved.name, moved.info, arg_id)
			return
		}
		if tc.ownership_storage_participates(borrow_name) {
			tc.ownership_add_borrow(borrow_name, call_name, pos, false)
			call_borrows << borrow_name
			return
		}
	}
	moved_base := tc.ownership_mark_fn_param_descendant_from_expr(info.name, param_idx, suffix, arg_id, pos)
	arg_name := tc.ownership_expr_ident_name(arg_id)
	if arg_name.len > 0 {
		if moved_base {
			// The collapsed field moved the whole base value into the parameter.
			// Its owning descendants are part of that same value, so reattribute
			// them instead of moving them a second time (which would overlap the
			// move already recorded for the base).
			for source_name in tc.ownership_owned_descendant_names(arg_name) {
				source_suffix := source_name[arg_name.len..]
				tc.ownership_add_fn_param_descendant(info.name, param_idx, suffix + source_suffix, tc.ownership_type_name_for_var(source_name))
				mut st := tc.ownership_state()
				st.owned_vars.delete(source_name)
				st.owned_var_types.delete(source_name)
				st.moved_vars.delete(source_name)
			}
		} else {
			tc.ownership_transfer_owned_descendants_to_param_with_suffix(arg_name, info.name, param_idx, suffix, pos)
		}
	}
}

fn (mut tc TypeChecker) ownership_consume_conditional_call_arg(fn_name string, param_idx int, suffix string, arg_id flat.NodeId, target_type Type, pos flat.NodeId) bool {
	if fn_name == '' || param_idx < 0 {
		return false
	}
	id := tc.ownership_sum_wrapped_value(arg_id, target_type)
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind !in [.if_expr, .match_stmt, .or_expr] {
		return false
	}
	tmp_name := '${fn_name}__conditional_arg_${param_idx}_${int(pos)}'
	mut moved_sources := []OwnershipConditionalMoveSource{}
	mut marked := tc.ownership_collect_conditional_result(tmp_name, id, target_type, pos, mut moved_sources)
	for move in moved_sources {
		tc.ownership_reject_global_move(move.source, pos, fn_name, true)
		if tc.ownership_move_var_result(move.source, fn_name, pos, true, fn_name, true) {
			tc.ownership_mark_call_param_owned(fn_name, param_idx, suffix + move.target_suffix, tc.ownership_type_name_for_var(move.source))
			marked = true
		}
	}
	if tmp_name in tc.ownership_state().owned_vars {
		tc.ownership_mark_call_param_owned(fn_name, param_idx, suffix, tc.ownership_type_name_for_var(tmp_name))
		marked = true
	}
	for owned_name in tc.ownership_owned_descendant_names(tmp_name) {
		source_suffix := owned_name[tmp_name.len..]
		tc.ownership_mark_call_param_owned(fn_name, param_idx, suffix + source_suffix, tc.ownership_type_name_for_var(owned_name))
		marked = true
	}
	tc.ownership_clear_temp_storage(tmp_name)
	tc.ownership_flush_value_branch_moves()
	return marked
}

fn (mut tc TypeChecker) ownership_mark_call_param_owned(fn_name string, param_idx int, suffix string, type_name_id u32) {
	if suffix != '' {
		tc.ownership_add_fn_param_descendant(fn_name, param_idx, suffix, type_name_id)
		return
	}
	mut st := tc.ownership_state()
	st.mark_fn_param_key_owned('${fn_name}__param_${param_idx}')
}

fn (mut tc TypeChecker) ownership_clear_temp_storage(name string) {
	mut st := tc.ownership_state()
	st.owned_vars.delete(name)
	st.owned_var_types.delete(name)
	st.moved_vars.delete(name)
	st.array_lengths.delete(name)
	tc.ownership_clear_descendant_state(name)
}

fn (mut tc TypeChecker) ownership_mark_fn_param_aggregate_literal_descendants(fn_name string, param_idx int, base_suffix string, expr_id flat.NodeId, pos flat.NodeId) bool {
	if fn_name == '' || param_idx < 0 || !tc.valid_node_id(expr_id) {
		return false
	}
	id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.array_literal {
			mut marked := false
			for i in 0 .. node.children_count {
				elem_id := tc.a.child(&node, i)
				suffix := '${base_suffix}[${i}]'
				if tc.ownership_mark_fn_param_aggregate_literal_descendants(fn_name, param_idx, suffix, elem_id, pos)
					|| tc.ownership_mark_fn_param_descendant_from_expr(fn_name, param_idx, suffix, elem_id, pos) {
					marked = true
				}
			}
			return marked
		}
		.array_init {
			mut marked := false
			mut elem_idx := 0
			for i in 0 .. node.children_count {
				child_id := tc.a.child(&node, i)
				child := tc.a.nodes[int(child_id)]
				if child.kind == .field_init {
					if child.value == 'init' && child.children_count > 0 {
						init_id := tc.a.child(&child, 0)
						suffix := '${base_suffix}[*]'
						if tc.ownership_mark_fn_param_aggregate_literal_descendants(fn_name, param_idx, suffix, init_id, pos)
							|| tc.ownership_mark_fn_param_descendant_from_expr(fn_name, param_idx, suffix, init_id, pos) {
							marked = true
						}
					}
					continue
				}
				suffix := '${base_suffix}[${elem_idx}]'
				if tc.ownership_mark_fn_param_aggregate_literal_descendants(fn_name, param_idx, suffix, child_id, pos)
					|| tc.ownership_mark_fn_param_descendant_from_expr(fn_name, param_idx, suffix, child_id, pos) {
					marked = true
				}
				elem_idx++
			}
			return marked
		}
		.map_init {
			mut marked := false
			for i := 0; i < node.children_count; i += 2 {
				if i + 1 >= node.children_count {
					continue
				}
				key_id := tc.a.child(&node, i)
				key_suffix := ownership_map_key_storage_suffix(base_suffix)
				if tc.ownership_mark_fn_param_aggregate_literal_descendants(fn_name, param_idx, key_suffix, key_id, pos)
					|| tc.ownership_mark_fn_param_descendant_from_expr(fn_name, param_idx, key_suffix, key_id, pos) {
					marked = true
				}
				key_part := tc.ownership_index_key_part(key_id)
				if key_part.len == 0 {
					continue
				}
				value_id := tc.a.child(&node, i + 1)
				suffix := '${base_suffix}[${key_part}]'
				if tc.ownership_mark_fn_param_aggregate_literal_descendants(fn_name, param_idx, suffix, value_id, pos)
					|| tc.ownership_mark_fn_param_descendant_from_expr(fn_name, param_idx, suffix, value_id, pos) {
					marked = true
				}
			}
			return marked
		}
		.struct_init {
			init_type := tc.parse_type(node.source_value_id())
			if init_type !is Struct {
				return false
			}
			fields := tc.structs[(init_type as Struct).source_type_id()] or { []StructField{} }
			mut marked := false
			for i in 0 .. node.children_count {
				field_id := tc.a.child(&node, i)
				field := tc.a.nodes[int(field_id)]
				if field.kind != .field_init || field.children_count == 0 {
					continue
				}
				mut field_name := field.value
				if field_name.len == 0 && i < fields.len {
					field_name = fields[i].name
				}
				if field_name.len == 0 {
					continue
				}
				value_id := tc.a.child(&field, 0)
				suffix := '${base_suffix}.${field_name}'
				if tc.ownership_mark_fn_param_aggregate_literal_descendants(fn_name, param_idx, suffix, value_id, pos)
					|| tc.ownership_mark_fn_param_descendant_from_expr(fn_name, param_idx, suffix, value_id, pos) {
					marked = true
				}
			}
			return marked
		}
		.assoc {
			init_type := tc.resolve_type(id)
			if init_type !is Struct || node.children_count == 0 {
				return false
			}
			fields := tc.structs[(init_type as Struct).source_type_id()] or { []StructField{} }
			mut marked := false
			mut explicit_fields := map[string]bool{}
			for i in 1 .. node.children_count {
				field_id := tc.a.child(&node, i)
				field := tc.a.nodes[int(field_id)]
				if field.kind != .field_init || field.children_count == 0 {
					continue
				}
				mut field_name := field.value
				field_idx := i - 1
				if field_name.len == 0 && field_idx < fields.len {
					field_name = fields[field_idx].name
				}
				if field_name.len > 0 {
					explicit_fields[field_name] = true
				}
			}
			base_id := tc.a.child(&node, 0)
			if tc.ownership_mark_fn_param_assoc_base_descendants(fn_name, param_idx, base_suffix, base_id, explicit_fields, pos) {
				marked = true
			}
			for i in 1 .. node.children_count {
				field_id := tc.a.child(&node, i)
				field := tc.a.nodes[int(field_id)]
				if field.kind != .field_init || field.children_count == 0 {
					continue
				}
				mut field_name := field.value
				field_idx := i - 1
				if field_name.len == 0 && field_idx < fields.len {
					field_name = fields[field_idx].name
				}
				if field_name.len == 0 {
					continue
				}
				value_id := tc.a.child(&field, 0)
				suffix := '${base_suffix}.${field_name}'
				if tc.ownership_mark_fn_param_aggregate_literal_descendants(fn_name, param_idx, suffix, value_id, pos)
					|| tc.ownership_mark_fn_param_descendant_from_expr(fn_name, param_idx, suffix, value_id, pos) {
					marked = true
				}
			}
			return marked
		}
		else {}
	}

	return false
}

fn (mut tc TypeChecker) ownership_mark_fn_param_assoc_base_descendants(fn_name string, param_idx int, base_suffix string, base_id flat.NodeId, explicit_fields map[string]bool, pos flat.NodeId) bool {
	base_name := tc.ownership_expr_ident_name(base_id)
	if base_name.len == 0 {
		if tc.ownership_mark_fn_param_aggregate_literal_descendants(fn_name, param_idx, base_suffix, base_id, pos) {
			return true
		}
		return tc.ownership_mark_fn_param_descendant_from_expr(fn_name, param_idx, base_suffix, base_id, pos)
	}
	mut marked := false
	mut st := tc.ownership_state()
	if base_name in st.owned_vars {
		tc.ownership_reject_global_move(base_name, pos, fn_name, true)
		type_name := tc.ownership_type_name_for_var(base_name)
		if tc.ownership_move_var_result(base_name, fn_name, pos, true, fn_name, true) {
			tc.ownership_note_moved_assoc_base(base_name, base_id, explicit_fields)
			tc.ownership_mark_call_param_owned(fn_name, param_idx, base_suffix, type_name)
			marked = true
		}
	}
	for source_name in tc.ownership_owned_descendant_names(base_name) {
		if ownership_assoc_base_descendant_overridden(base_name, source_name, explicit_fields) {
			continue
		}
		suffix := base_suffix + source_name[base_name.len..]
		type_name := tc.ownership_type_name_for_var(source_name)
		if tc.ownership_move_var_result(source_name, fn_name, pos, true, fn_name, true) {
			tc.ownership_add_fn_param_descendant(fn_name, param_idx, suffix, type_name)
			marked = true
		}
	}
	return marked
}

fn (mut tc TypeChecker) ownership_mark_fn_param_descendant_from_expr(fn_name string, param_idx int, suffix string, expr_id flat.NodeId, pos flat.NodeId) bool {
	if fn_name == '' || param_idx < 0 || suffix == '' || !tc.valid_node_id(expr_id) {
		return false
	}
	id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(id) {
		return false
	}
	source_name := tc.ownership_expr_ident_name(id)
	if source_name.len > 0 && source_name in tc.ownership_state().owned_vars {
		tc.ownership_reject_global_move(source_name, pos, fn_name, true)
		if moved := tc.ownership_state().moved_vars[source_name] {
			tc.ownership_report_moved(source_name, moved, id)
			return false
		}
		tc.ownership_move_var(source_name, fn_name, pos, true, fn_name, true)
		tc.ownership_add_fn_param_descendant(fn_name, param_idx, suffix, tc.ownership_type_name_for_var(source_name))
		return true
	}
	if source_name.len > 0
		&& tc.ownership_transfer_owned_descendants_to_param_with_suffix(source_name, fn_name, param_idx, suffix, pos) {
		return true
	}
	if tc.ownership_expr_creates_owned_value(id) || tc.ownership_expr_is_owned_clone_call(id)
		|| tc.ownership_type_is_owned(tc.resolve_type(id)) {
		tc.ownership_add_fn_param_descendant(fn_name, param_idx, suffix, tc.resolve_type(id).source_type_id())
		return true
	}
	return false
}

fn (mut tc TypeChecker) ownership_mark_return_aggregate_literal_descendants(fn_name string, slot_idx int, base_suffix string, expr_id flat.NodeId, pos flat.NodeId) bool {
	if fn_name == '' || slot_idx < 0 || !tc.valid_node_id(expr_id) {
		return false
	}
	id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.array_literal {
			mut marked := false
			for i in 0 .. node.children_count {
				elem_id := tc.a.child(&node, i)
				suffix := '${base_suffix}[${i}]'
				if tc.ownership_mark_return_aggregate_literal_descendants(fn_name, slot_idx, suffix, elem_id, pos)
					|| tc.ownership_add_return_descendant_from_expr(fn_name, slot_idx, suffix, elem_id, pos) {
					marked = true
				}
			}
			return marked
		}
		.array_init {
			mut marked := false
			mut elem_idx := 0
			for i in 0 .. node.children_count {
				child_id := tc.a.child(&node, i)
				child := tc.a.nodes[int(child_id)]
				if child.kind == .field_init {
					if child.value == 'init' && child.children_count > 0 {
						init_id := tc.a.child(&child, 0)
						suffix := '${base_suffix}[*]'
						if tc.ownership_mark_return_aggregate_literal_descendants(fn_name, slot_idx, suffix, init_id, pos)
							|| tc.ownership_add_return_descendant_from_expr(fn_name, slot_idx, suffix, init_id, pos) {
							marked = true
						}
					}
					continue
				}
				suffix := '${base_suffix}[${elem_idx}]'
				if tc.ownership_mark_return_aggregate_literal_descendants(fn_name, slot_idx, suffix, child_id, pos)
					|| tc.ownership_add_return_descendant_from_expr(fn_name, slot_idx, suffix, child_id, pos) {
					marked = true
				}
				elem_idx++
			}
			return marked
		}
		.map_init {
			mut marked := false
			for i := 0; i < node.children_count; i += 2 {
				if i + 1 >= node.children_count {
					continue
				}
				key_id := tc.a.child(&node, i)
				key_suffix := ownership_map_key_storage_suffix(base_suffix)
				if tc.ownership_mark_return_aggregate_literal_descendants(fn_name, slot_idx, key_suffix, key_id, pos)
					|| tc.ownership_add_return_descendant_from_expr(fn_name, slot_idx, key_suffix, key_id, pos) {
					marked = true
				}
				key_part := tc.ownership_index_key_part(key_id)
				if key_part.len == 0 {
					continue
				}
				value_id := tc.a.child(&node, i + 1)
				suffix := '${base_suffix}[${key_part}]'
				if tc.ownership_mark_return_aggregate_literal_descendants(fn_name, slot_idx, suffix, value_id, pos)
					|| tc.ownership_add_return_descendant_from_expr(fn_name, slot_idx, suffix, value_id, pos) {
					marked = true
				}
			}
			return marked
		}
		.struct_init {
			init_type := tc.parse_type(node.source_value_id())
			if init_type !is Struct {
				return false
			}
			fields := tc.structs[(init_type as Struct).source_type_id()] or { []StructField{} }
			mut marked := false
			mut explicit_fields := map[string]bool{}
			for i in 0 .. node.children_count {
				field_id := tc.a.child(&node, i)
				field := tc.a.nodes[int(field_id)]
				if field.kind != .field_init || field.children_count == 0 {
					continue
				}
				mut field_name := field.value
				if field_name.len == 0 && i < fields.len {
					field_name = fields[i].name
				}
				if field_name.len == 0 {
					continue
				}
				explicit_fields[field_name] = true
				value_id := tc.a.child(&field, 0)
				suffix := '${base_suffix}.${field_name}'
				if tc.ownership_mark_return_aggregate_literal_descendants(fn_name, slot_idx, suffix, value_id, pos)
					|| tc.ownership_add_return_descendant_from_expr(fn_name, slot_idx, suffix, value_id, pos) {
					marked = true
				}
			}
			if decl := tc.ownership_struct_decl_node((init_type as Struct).source_type_id()) {
				for i in 0 .. decl.children_count {
					field := tc.a.child_node(decl, i)
					if field.kind != .field_decl || field.children_count == 0
						|| field.value.len == 0 || field.value in explicit_fields {
						continue
					}
					default_id := tc.a.child(field, 0)
					suffix := '${base_suffix}.${field.value}'
					if tc.ownership_mark_return_aggregate_literal_descendants(fn_name, slot_idx, suffix, default_id, pos)
						|| tc.ownership_add_return_descendant_from_expr(fn_name, slot_idx, suffix, default_id, pos) {
						marked = true
					}
				}
			}
			return marked
		}
		.assoc {
			init_type := tc.resolve_type(id)
			if init_type !is Struct || node.children_count == 0 {
				return false
			}
			fields := tc.structs[(init_type as Struct).source_type_id()] or { []StructField{} }
			mut marked := false
			mut explicit_fields := map[string]bool{}
			for i in 1 .. node.children_count {
				field_id := tc.a.child(&node, i)
				field := tc.a.nodes[int(field_id)]
				if field.kind != .field_init || field.children_count == 0 {
					continue
				}
				mut field_name := field.value
				field_idx := i - 1
				if field_name.len == 0 && field_idx < fields.len {
					field_name = fields[field_idx].name
				}
				if field_name.len > 0 {
					explicit_fields[field_name] = true
				}
			}
			base_id := tc.a.child(&node, 0)
			base_name := tc.ownership_expr_ident_name(base_id)
			if base_name in tc.ownership_state().owned_vars
				&& tc.ownership_assoc_stores_base_part(node, base_name)
				&& tc.ownership_request_autofree_field_copy(base_id, tc.ownership_unwrap_expr(base_id), true) {
				// The result owns a copy of the base, which the function still frees.
				if base_suffix == '' {
					tc.ownership_state().mark_fn_return_owned(fn_name)
					tc.ownership_add_fn_return_slot(fn_name, slot_idx)
				} else {
					tc.ownership_add_fn_return_descendant(fn_name, slot_idx, base_suffix,
						tc.resolve_type(base_id).source_type_id())
				}
				marked = true
			} else if tc.ownership_mark_return_assoc_base_descendants(fn_name, slot_idx, base_suffix, base_id, explicit_fields, pos) {
				marked = true
			}
			for i in 1 .. node.children_count {
				field_id := tc.a.child(&node, i)
				field := tc.a.nodes[int(field_id)]
				if field.kind != .field_init || field.children_count == 0 {
					continue
				}
				mut field_name := field.value
				field_idx := i - 1
				if field_name.len == 0 && field_idx < fields.len {
					field_name = fields[field_idx].name
				}
				if field_name.len == 0 {
					continue
				}
				value_id := tc.a.child(&field, 0)
				suffix := '${base_suffix}.${field_name}'
				if tc.ownership_mark_return_aggregate_literal_descendants(fn_name, slot_idx, suffix, value_id, pos)
					|| tc.ownership_add_return_descendant_from_expr(fn_name, slot_idx, suffix, value_id, pos) {
					marked = true
				}
			}
			return marked
		}
		else {}
	}

	return false
}

// ownership_assoc_copies_reference makes a struct update copy its base when another value
// still owns it: a reference (`T{...r}`, where `r` is a `&T`), a `mut` parameter, or a field
// of another struct.
fn (mut tc TypeChecker) ownership_assoc_copies_reference(base_id flat.NodeId) bool {
	if !tc.autofree_mode || tc.cur_module == 'builtin' || tc.ownership_cur_fn_is_manualfree() {
		return false
	}
	clean_id := tc.ownership_unwrap_expr(base_id)
	if !tc.valid_node_id(clean_id) { return false }
	node := tc.a.node(clean_id)
	base_type := unalias_type(tc.resolve_type(clean_id))
	is_place := (node.kind == .ident && tc.visible_mut_param_binding_owns_name(node.value))
		|| (node.kind == .selector && tc.ownership_expr_ident_name(clean_id).len > 0)
	typ := if base_type is Pointer {
		base_type.base_type
	} else if is_place {
		base_type
	} else {
		return false
	}
	if unalias_type(typ) !is Struct || !tc.ownership_type_requires_destruction(typ)
		|| tc.ownership_borrowed_copy_missing_clone(clean_id, typ) != none {
		return false
	}
	mut st := tc.ownership_state()
	st.borrowed_projection_actions[int(base_id)] = .clone_value
	st.borrowed_projection_actions[int(clean_id)] = .clone_value
	return true
}

// ownership_assoc_stores_base_part reports a struct update that also stores a part of its base
// in a field that it sets, such as `T{...c, id: Id{name: c.kind}}`. If the update moved the
// base, both `kind` and `id.name` of the result would own the same string.
fn (mut tc TypeChecker) ownership_assoc_stores_base_part(node flat.Node, base string) bool {
	if !tc.autofree_mode { return false }
	for i in 1 .. node.children_count {
		if tc.ownership_expr_stores_part_of(tc.a.child(&node, i), base, 0) { return true }
	}
	return false
}

fn (mut tc TypeChecker) ownership_expr_stores_part_of(id flat.NodeId, base string, depth int) bool {
	if depth > 48 || !tc.valid_node_id(id) || !tc.ownership_expr_mentions_name(id, base) {
		return false
	}
	node := tc.a.node(id)
	match node.kind {
		.ident {
			return true
		}
		.selector, .index {
			return tc.ownership_type_requires_destruction(tc.resolve_type(id))
		}
		// These read their operands and give a new value.
		.infix, .string_interp, .is_expr, .in_expr {
			return false
		}
		.call {
			// The receiver and the arguments of a call that returns new storage are read.
			if tc.ownership_call_result_source_args(id).len == 0 { return false }
		}
		else {}
	}
	for i in 0 .. node.children_count {
		if tc.ownership_expr_stores_part_of(tc.a.child(node, i), base, depth + 1) { return true }
	}
	return false
}

fn (mut tc TypeChecker) ownership_mark_return_assoc_base_descendants(fn_name string, slot_idx int, base_suffix string, base_id flat.NodeId, explicit_fields map[string]bool, pos flat.NodeId) bool {
	base_name := tc.ownership_expr_ident_name(base_id)
	if base_name.len == 0 {
		if tc.ownership_mark_return_aggregate_literal_descendants(fn_name, slot_idx, base_suffix, base_id, pos) {
			return true
		}
		return tc.ownership_add_return_descendant_from_expr(fn_name, slot_idx, base_suffix, base_id, pos)
	}
	mut st := tc.ownership_state()
	if tc.ownership_autofree_clone_elem_copy(base_id, base_name)
		|| tc.ownership_assoc_copies_reference(base_id) {
		// The returned update gets its own clone of a container element, or of a field
		// such as `c.name` in `T{...c, name: Id{...c.name}}`, which stays with its owner
		// (see ownership_mark_assoc_literal_fields_with_mode).
		if base_suffix == '' {
			st.mark_fn_return_owned(fn_name)
			tc.ownership_add_fn_return_slot(fn_name, slot_idx)
		} else {
			tc.ownership_add_fn_return_descendant(fn_name, slot_idx, base_suffix,
				tc.resolve_type(base_id).source_type_id())
		}
		return true
	}
	mut marked := false
	if base_name in st.owned_vars {
		tc.ownership_reject_global_move(base_name, pos, fn_name, true)
		type_name := tc.ownership_type_name_for_var(base_name)
		if tc.ownership_move_var_result(base_name, fn_name, pos, true, fn_name, false) {
			tc.ownership_note_moved_assoc_base(base_name, base_id, explicit_fields)
			if base_suffix == '' {
				st.mark_fn_return_owned(fn_name)
				tc.ownership_add_fn_return_slot(fn_name, slot_idx)
			} else {
				tc.ownership_add_fn_return_descendant(fn_name, slot_idx, base_suffix, type_name)
			}
			marked = true
		}
	}
	for source_name in tc.ownership_owned_descendant_names(base_name) {
		if ownership_assoc_base_descendant_overridden(base_name, source_name, explicit_fields) {
			continue
		}
		suffix := base_suffix + source_name[base_name.len..]
		type_name := tc.ownership_type_name_for_var(source_name)
		if tc.ownership_move_var_result(source_name, fn_name, pos, true, fn_name, false) {
			tc.ownership_add_fn_return_descendant(fn_name, slot_idx, suffix, type_name)
			marked = true
		}
	}
	return marked
}

fn (mut tc TypeChecker) ownership_add_return_descendant_from_expr(fn_name string, slot_idx int, suffix string, expr_id flat.NodeId, pos flat.NodeId) bool {
	if fn_name == '' || slot_idx < 0 || suffix == '' || !tc.valid_node_id(expr_id) {
		return false
	}
	tmp_name := '${fn_name}__return_${slot_idx}${suffix}'
	if !tc.ownership_mark_storage_from_expr(tmp_name, expr_id, tc.resolve_type(expr_id), pos) {
		return false
	}
	type_name := tc.ownership_type_name_for_var(tmp_name)
	{
		mut st := tc.ownership_state()
		st.owned_vars.delete(tmp_name)
		st.owned_var_types.delete(tmp_name)
		st.moved_vars.delete(tmp_name)
	}
	tc.ownership_add_fn_return_descendant(fn_name, slot_idx, suffix, type_name)
	return true
}

// Explicit destruction consumes a named sum owner as storage, even when its
// active variant is smartcast. Borrowed projections keep the normal copy policy.
fn (mut tc TypeChecker) ownership_consume_named_sum_drop_arg(call flat.Node, call_name string, arg_id flat.NodeId) bool {
	if call.children_count != 2 || !checker_ownership_drop_intrinsic_name(call_name)
		|| (tc.fn_type_modules[call_name] or { '' }) != 'builtin' {
		return false
	}
	callee_id := tc.ownership_unwrap_expr(tc.a.child(&call, 0))
	callee := tc.a.node(callee_id)
	if callee.kind == .ident {
		if _ := tc.cur_scope.lookup_id(callee.name_id()) {
			return false
		}
	}
	clean_id := tc.ownership_unwrap_expr(arg_id)
	if !tc.valid_node_id(clean_id) { return false }
	arg := tc.a.node(clean_id)
	if arg.kind != .ident { return false }
	mut st := tc.ownership_state()
	if arg.value !in st.owned_vars { return false }
	// Successful branch narrowing changes the lexical view, not the owned storage.
	owned_type_name := st.owned_var_types.type_id(arg.value) or { return false }
	declared := tc.parse_type(owned_type_name)
	if unalias_type(declared) !is SumType { return false }
	tc.ownership_reject_global_move(arg.value, arg_id, call_name, true)
	descendants := tc.ownership_owned_descendant_names(arg.value)
	if tc.ownership_move_var_result(arg.value, call_name, arg_id, true, call_name, true) {
		st.owned_sum_drop_reads[int(clean_id)] = true
		for source_name in descendants {
			type_name := tc.ownership_type_name_for_var(source_name)
			st.owned_vars.delete(source_name)
			st.owned_var_types.delete(source_name)
			st.moved_vars[source_name] = MovedVar{
				...st.moved_vars[arg.value]
				type_name: type_name
			}
		}
	}
	return true
}

// Array searches have synthetic call info with an empty name. Only the builtin
// methods borrow both inputs. A user method with the same name may consume them.
fn (tc &TypeChecker) ownership_array_call_borrows_inputs(node flat.Node, info CallInfo) bool {
	if !info.has_receiver || node.children_count != 2 || info.params.len != 2 {
		return false
	}
	callee := tc.a.child_node(&node, 0)
	if callee.kind != .selector || callee.children_count == 0 {
		return false
	}
	if info.name in ['[]string.join', 'array.join'] {
		return tc.ownership_fn_declared_in_builtin('[]string.join')
	}
	if callee.value !in ['contains', 'index', 'last_index'] {
		return false
	}
	if info.name != '' {
		return checker_is_raw_collection_method_name(info.name, 'array.')
			&& tc.ownership_fn_declared_in_builtin(info.name)
	}
	receiver := unalias_and_unwrap_pointer_type(info.params[0])
	return receiver is Array || receiver is ArrayFixed
}

fn (mut tc TypeChecker) ownership_after_call(id flat.NodeId, node flat.Node, info CallInfo) {
	tc.ownership_clear_waited_thread_handle(node)
	if tc.ownership_array_call_borrows_inputs(node, info) {
		return
	}
	if tc.ownership != unsafe { nil } && tc.ownership.library_body_depth > 0 {
		if tc.ownership.suppressed_checks == 0 {
			tc.ownership_copy_library_call_args(id, node, info)
		}
		return
	}
	if tc.ownership_effects_disabled() {
		return
	}
	if tc.autofree_mode {
		tc.ownership_autofree_clone_insert_value(id, node, info)
		tc.ownership_autofree_copy_retained_args(id, node, info)
		return
	}
	mut st := tc.ownership_state()
	call_name := if info.name.len > 0 { info.name } else { tc.ownership_call_name(id) }
	mut call_borrows := []string{}
	if info.has_receiver && node.children_count > 0 && info.params.len > 0 {
		fn_node := tc.a.child_node(&node, 0)
		if fn_node.kind == .selector && fn_node.children_count > 0 {
			recv_id := tc.a.child(fn_node, 0)
			recv_name := tc.ownership_expr_ident_name(recv_id)
			mut recv_type := tc.resolve_type(recv_id)
			mut recv_requires_move := tc.ownership_type_is_owned(recv_type)
				|| tc.ownership_type_requires_destruction(recv_type)
			if !recv_requires_move && (tc.ownership_type_is_owned(info.params[0])
				|| tc.ownership_type_requires_destruction(info.params[0])) {
				recv_type = info.params[0]
				recv_requires_move = true
			}
			if !recv_requires_move && recv_name.len > 0 {
				if _ := tc.ownership_owned_global_type_name(recv_name) {
					recv_requires_move = true
				}
			}
			if tc.ownership_reject_value_drop_interface_receiver(recv_id, recv_type, fn_node.value) {
				return
			}
			if !tc.ownership_method_keeps_receiver(fn_node.value)
				&& !tc.ownership_array_builtin_keeps_receiver(recv_id, fn_node.value)
				&& !tc.ownership_map_builtin_keeps_receiver(recv_id, fn_node.value)
				&& !tc.ownership_string_builtin_keeps_receiver(recv_id, fn_node.value) {
				if info.params[0] is Pointer {
					if recv_name.len > 0 && tc.ownership_storage_participates(recv_name) {
						tc.ownership_add_borrow(recv_name, call_name, id, tc.ownership_call_param_is_mut(call_name, 0))
						call_borrows << recv_name
					}
				} else if recv_requires_move {
					if tc.ownership_borrowed_projection_action(recv_id, recv_id) != .not_borrowed {
						// The receiver is a shallow copy of retained storage. The
						// clone-or-reject decision was recorded above; never also
						// move the source into the callee.
					} else if recv_name.len > 0 {
						if !tc.ownership_sum_loan_moves_with_value(recv_name, recv_type, id) {
							tc.ownership_reject_global_move(recv_name, id, call_name, true)
						}
						if recv_name in st.owned_vars {
							descendants := tc.ownership_owned_descendant_names(recv_name)
							if tc.ownership_move_var_result(recv_name, call_name, id, true, call_name, true) {
								st.mark_fn_param_key_owned('${call_name}__param_0')
								for source_name in descendants {
									suffix := source_name[recv_name.len..]
									tc.ownership_add_fn_param_descendant(call_name, 0, suffix, tc.ownership_type_name_for_var(source_name))
									st.owned_vars.delete(source_name)
									st.owned_var_types.delete(source_name)
									st.moved_vars.delete(source_name)
								}
							}
						} else {
							tc.ownership_transfer_owned_descendants_to_param(recv_name, call_name, 0, id)
						}
					} else {
						_ := tc.ownership_consume_conditional_call_arg(call_name, 0, '', recv_id, recv_type, id)
					}
				}
			}
		}
	}
	for i in 1 .. node.children_count {
		arg_node := tc.a.child_node(&node, i)
		arg_value_id := tc.call_arg_value(tc.a.child(&node, i))
		arg_id := tc.spread_arg_value(arg_value_id) or { arg_value_id }
		if tc.ownership_consume_named_sum_drop_arg(node, call_name, arg_id) {
			continue
		}
		if arg_node.kind == .field_init {
			tc.ownership_after_collapsed_field_arg(node, info, arg_node, arg_id, id, call_name, mut call_borrows)
			continue
		}
		param_idx := tc.ownership_call_arg_decl_param_idx(info, i)
		type_param_idx := param_idx + tc.ownership_call_arg_shift(node, info)
		variadic_elem_idx := tc.ownership_call_arg_variadic_elem_idx(info, type_param_idx, arg_value_id)
		target_param_idx := tc.ownership_call_arg_variadic_decl_param_idx(param_idx, variadic_elem_idx)
		target_suffix := ownership_call_arg_variadic_suffix(variadic_elem_idx)
		expected := tc.ownership_call_arg_expected_type(info, type_param_idx, variadic_elem_idx)
		if tc.ownership_standard_arg_is_borrowed(call_name, param_idx, expected) {
			continue
		}
		if tc.ownership_clone_nonowned_string_call_arg(call_name, target_param_idx, target_suffix, arg_id, expected) {
			continue
		}
		if tc.ownership_mark_array_insert_prepend_arg(node, call_name, param_idx, arg_id, id) {
			_ = tc.ownership_borrowed_projection_action(arg_id, arg_id)
			continue
		}
		if expected !is Void && expected !is Pointer
			&& !tc.ownership_deref_arg_borrows(info, arg_id, call_name, target_param_idx,
				type_param_idx, target_suffix, expected)
			&& tc.ownership_borrowed_projection_action(arg_id, arg_id) != .not_borrowed {
			continue
		}
		if tc.ownership_prepare_receiver_alias_arg_clone(node, info, arg_id, expected) {
			continue
		}
		borrow_param_idx := if variadic_elem_idx >= 0 {
			info.params.len - 1
		} else {
			type_param_idx
		}
		borrow_name := if expected is Pointer {
			explicit := tc.ownership_borrowed_name(arg_id)
			if explicit.len > 0 {
				explicit
			} else {
				tc.ownership_expr_ident_name(arg_id)
			}
		} else {
			tc.ownership_borrowed_name(arg_id)
		}
		if borrow_name.len > 0 {
			if moved := tc.ownership_moved_conflict(borrow_name) {
				if moved.name == borrow_name && moved.info.moved_to == call_name
					&& moved.info.move_pos == arg_id {
					continue
				}
				tc.ownership_report_moved(moved.name, moved.info, arg_id)
				continue
			}
		}
		if borrow_name.len > 0 && tc.ownership_storage_participates(borrow_name) {
			tc.ownership_add_borrow(borrow_name, call_name, id, tc.ownership_call_param_is_mut(call_name, borrow_param_idx))
			call_borrows << borrow_name
			continue
		}
		method_value := tc.ownership_consume_method_value_receiver(arg_id, call_name, arg_id)
		if method_value.consumed {
			if method_value.borrow_name.len > 0 {
				call_borrows << method_value.borrow_name
			}
			continue
		}
		arg_name := tc.ownership_expr_ident_name(arg_id)
		if arg_name.len == 0 {
			if expected !is Void && expected !is Pointer {
				if tc.ownership_consume_array_element_method_result(arg_id, call_name, arg_id) {
					continue
				}
				if tc.ownership_consume_conditional_call_arg(call_name, target_param_idx, target_suffix, arg_id, expected, arg_id) {
					continue
				}
				tc.ownership_mark_fn_param_aggregate_literal_descendants(call_name, target_param_idx, target_suffix, arg_id, arg_id)
			}
			continue
		}
		if moved := tc.ownership_moved_conflict(arg_name) {
			if moved.name == arg_name && moved.info.moved_to == call_name
				&& moved.info.move_pos == arg_id {
				continue
			}
			tc.ownership_report_moved(moved.name, moved.info, arg_id)
			continue
		}
		// Reading a Copy field through a borrowed aggregate does not move from the
		// borrow. Only ownership-bearing arguments need the borrowed-alias move
		// rejection below (for example, passing `borrowed.value` when it is a
		// `string`; passing `borrowed.tag` when it is an enum is a plain copy).
		if _ := tc.ownership_borrowed_alias_source(arg_name, false) {
			if tc.ownership_type_requires_destruction(tc.resolve_type(arg_id)) {
				// A `mut`/reference argument reborrows the borrowed storage; it moves nothing.
				if expected !is Pointer {
					tc.ownership_reject_global_move(arg_name, arg_id, call_name, true)
				}
				continue
			}
		} else {
			tc.ownership_reject_global_move(arg_name, arg_id, call_name, true)
		}
		mut moved_base := false
		if arg_name in st.owned_vars {
			// The aggregate and its ownership-bearing fields describe one value.
			// Move the base once, retain descendant metadata for return-from-param
			// analysis, and clear the overlapping source entries without attempting
			// to move them a second time.
			descendants := tc.ownership_owned_descendant_names(arg_name)
			type_name := tc.ownership_type_name_for_var(arg_name)
			if tc.ownership_move_var_result(arg_name, call_name, arg_id, true, call_name, true) {
				moved_base = true
				if variadic_elem_idx >= 0 {
					tc.ownership_add_fn_param_descendant(call_name, target_param_idx, target_suffix, type_name)
				} else {
					st.mark_fn_param_key_owned('${call_name}__param_${param_idx}')
				}
				for source_name in descendants {
					suffix := source_name[arg_name.len..]
					target_name := target_suffix + suffix
					descendant_type_name := tc.ownership_type_name_for_var(source_name)
					tc.ownership_add_fn_param_descendant(call_name, target_param_idx, target_name, descendant_type_name)
					st.owned_vars.delete(source_name)
					st.owned_var_types.delete(source_name)
					// Keep the exact transferred element available to return summaries.
					st.moved_vars[source_name] = MovedVar{
						...st.moved_vars[arg_name]
						type_name: descendant_type_name
					}
				}
			}
		} else {
			moved_types := tc.ownership_move_overlapping_dynamic_storage(arg_name, call_name, arg_id, true, call_name, true)
			if moved_types.len > 0 {
				if variadic_elem_idx >= 0 {
					tc.ownership_add_fn_param_descendant(call_name, target_param_idx, target_suffix, moved_types[0])
				} else {
					st.mark_fn_param_key_owned('${call_name}__param_${param_idx}')
				}
			}
		}
		if expected !is Void && expected !is Pointer && !moved_base {
			tc.ownership_transfer_owned_descendants_to_param_with_suffix(arg_name, call_name, target_param_idx, target_suffix, arg_id)
		}
	}
	for name in call_borrows {
		tc.ownership_release_borrow(name, call_name)
	}
}

// ownership_copy_library_call_args handles a call made by a body that keeps V's value
// semantics (see ownership_file_keeps_value_semantics). Such a body still shares every value
// it passes, so a callee that owns and destroys a by-value parameter receives an independent
// copy of it. That is a builtin or program function whose parameter has an owned type, or one
// that another call site moved an owned value into. A library callee owns nothing, so it
// receives the value itself.
fn (mut tc TypeChecker) ownership_copy_library_call_args(id flat.NodeId, node flat.Node, info CallInfo) {
	call_name := if info.name.len > 0 { info.name } else { tc.ownership_call_name(id) }
	if call_name == '' {
		return
	}
	if file := tc.fn_type_files[call_name] {
		if tc.ownership_file_keeps_value_semantics(file) {
			return
		}
	}
	mut st := tc.ownership_state()
	for i in 1 .. node.children_count {
		arg_node := tc.a.child_node(&node, i)
		if arg_node.kind == .field_init || arg_node.is_mut {
			continue
		}
		arg_value_id := tc.call_arg_value(tc.a.child(&node, i))
		arg_id := tc.spread_arg_value(arg_value_id) or { arg_value_id }
		param_idx := tc.ownership_call_arg_decl_param_idx(info, i)
		type_param_idx := param_idx + tc.ownership_call_arg_shift(node, info)
		variadic_elem_idx := tc.ownership_call_arg_variadic_elem_idx(info, type_param_idx,
			arg_value_id)
		target_param_idx := tc.ownership_call_arg_variadic_decl_param_idx(param_idx,
			variadic_elem_idx)
		target_suffix := ownership_call_arg_variadic_suffix(variadic_elem_idx)
		expected := tc.ownership_call_arg_expected_type(info, type_param_idx, variadic_elem_idx)
		if expected is Void || expected is Pointer
			|| tc.ownership_standard_arg_is_borrowed(call_name, param_idx, expected)
			|| !tc.ownership_call_param_takes_ownership(call_name, target_param_idx, target_suffix,
				expected) || tc.ownership_expr_creates_owned_value(arg_id) {
			continue
		}
		clean_id := tc.ownership_unwrap_expr(arg_id)
		if !tc.valid_node_id(clean_id) {
			continue
		}
		if _ := tc.ownership_default_clone_missing_method(expected) {
			continue
		}
		st.borrowed_projection_actions[int(arg_id)] = .clone_value
		st.borrowed_projection_actions[int(clean_id)] = .clone_value
	}
}

// ownership_call_param_takes_ownership reports whether the callee owns and drops a by-value
// parameter: an owned type, or one that a call site transferred ownership into.
fn (mut tc TypeChecker) ownership_call_param_takes_ownership(fn_name string, param_idx int, suffix string, typ Type) bool {
	if tc.ownership_type_is_owned(typ) || tc.ownership_builtin_string_arg_escapes(fn_name, param_idx, typ) {
		return true
	}
	st := tc.ownership_state()
	if suffix == '' && '${fn_name}__param_${param_idx}' in st.ownership_fn_params {
		return true
	}
	for desc in st.ownership_fn_param_descs[fn_name] {
		if desc.param_idx == param_idx && desc.suffix == suffix {
			return true
		}
	}
	return false
}

// ownership_expr_is_pointer_deref reports whether `id` is a dereference `*p`, which
// only ever reads the pointee and cannot transfer ownership of it.
fn (tc &TypeChecker) ownership_expr_is_pointer_deref(id flat.NodeId) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.nodes[int(clean_id)]
	return node.kind == .prefix && node.op == .mul && node.children_count > 0
}

// ownership_deref_arg_borrows reports whether a call argument that dereferences a
// pointer can stay a borrow: the callee does not own the parameter, cannot retain it,
// and the value has no independent clone to hand it anyway.
fn (mut tc TypeChecker) ownership_deref_arg_borrows(info CallInfo, arg_id flat.NodeId, fn_name string, param_idx int, type_param_idx int, suffix string, expected Type) bool {
	if !tc.ownership_expr_is_pointer_deref(arg_id) {
		return false
	}
	if tc.ownership_default_clone_missing_method(tc.resolve_type(arg_id)) == none {
		return false
	}
	if !tc.ownership_callee_cannot_retain_arg(info, fn_name, type_param_idx) {
		return false
	}
	return !tc.ownership_call_param_takes_ownership(fn_name, param_idx, suffix, expected)
}

// ownership_callee_cannot_retain_arg reports whether the signature of a called function
// leaves it no caller-visible storage to keep a by-value argument in: no `mut` or
// reference parameter besides the argument itself, a plain-data return value, and no
// `main` globals. A deref argument that the callee could store (`h.v = v`, `arr << v`)
// would alias a box that the pointee's owner still drops.
fn (mut tc TypeChecker) ownership_callee_cannot_retain_arg(info CallInfo, fn_name string, type_param_idx int) bool {
	if fn_name == '' || !info.params_known || info.is_variadic || info.is_c_variadic
		|| tc.main_global_names.len > 0 {
		return false
	}
	if type_param_idx < 0 || type_param_idx >= info.params.len {
		return false
	}
	param_mut := tc.ownership_state().fn_param_mut(fn_name) or { return false }
	for is_mut in param_mut {
		if is_mut {
			return false
		}
	}
	for i, param in info.params {
		if i != type_param_idx && !ownership_type_is_plain_data(param) {
			return false
		}
	}
	return ownership_type_is_plain_data(info.return_type)
}

// ownership_type_is_plain_data reports whether a value of `typ` holds no references that
// could point at, or own, storage outside of it (numbers, bools, strings and enums).
fn ownership_type_is_plain_data(typ Type) bool {
	t := *unalias_type(typ)
	return match t {
		Void, Primitive, String, Char, Rune, ISize, USize, Enum { true }
		OptionType { ownership_type_is_plain_data(*t.base_type) }
		ResultType { ownership_type_is_plain_data(*t.base_type) }
		else { false }
	}
}

// A by-value String parameter can become owning through another call site. Give that
// callee independent storage when this call passes a regular string or a borrowed view.
// The caller keeps its non-owning value, while an existing owner keeps its move semantics.
fn (mut tc TypeChecker) ownership_clone_nonowned_string_call_arg(fn_name string, param_idx int, suffix string, arg_id flat.NodeId, expected Type) bool {
	if unalias_type(expected) !is String {
		return false
	}
	mut st := tc.ownership_state()
	mut param_owned := '${fn_name}__param_${param_idx}' in st.ownership_fn_params
		|| tc.ownership_builtin_string_arg_escapes(fn_name, param_idx, expected)
	if !param_owned {
		for desc in st.ownership_fn_param_descs[fn_name] {
			if desc.param_idx == param_idx && desc.suffix == suffix && desc.type_name == flat.source_type_string {
				param_owned = true
				break
			}
		}
	}
	if !param_owned {
		return false
	}
	arg_name := tc.ownership_expr_ident_name(arg_id)
	if arg_name.len > 0 {
		if _ := tc.ownership_moved_conflict(arg_name) {
			return false
		}
	}
	if (arg_name.len > 0 && arg_name in st.owned_vars)
		|| tc.ownership_expr_creates_owned_value(arg_id) {
		return false
	}
	clean_id := tc.ownership_unwrap_expr(arg_id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	pop_source := tc.ownership_array_pop_source_key(clean_id)
	if pop_source != '' && (pop_source in st.owned_vars
		|| tc.ownership_owned_dynamic_overlap_names(pop_source).len > 0) {
		// A removed owner transfers directly to the callee. Let the normal argument
		// consumption path move it and update the array before considering a clone.
		return false
	}
	if tc.ownership_clone_nonowned_string_conditional_args(fn_name, param_idx, suffix, clean_id, expected) {
		_ = tc.ownership_consume_conditional_call_arg(fn_name, param_idx, suffix, arg_id, expected, arg_id)
		return true
	}
	if tc.ownership_consume_conditional_call_arg(fn_name, param_idx, suffix, arg_id, expected, arg_id) {
		return true
	}
	st.borrowed_projection_actions[int(arg_id)] = .clone_value
	st.borrowed_projection_actions[int(clean_id)] = .clone_value
	if pop_source != '' {
		// Cloning a non-owning result still evaluates the pop and removes its slot.
		_ = tc.ownership_consume_array_element_method_result(arg_id, fn_name, arg_id)
	}
	return true
}

fn (mut tc TypeChecker) ownership_clone_nonowned_string_conditional_args(fn_name string, param_idx int, suffix string, id flat.NodeId, expected Type) bool {
	node := tc.a.nodes[int(id)]
	if node.kind == .if_expr {
		for i in 1 .. node.children_count {
			branch_id := tc.a.child(&node, i)
			tail_id := if tc.a.nodes[int(branch_id)].kind == .if_expr {
				branch_id
			} else {
				tc.branch_tail_expr_id(branch_id)
			}
			if tc.valid_node_id(tail_id) && unalias_type(tc.resolve_type(tail_id)) is String {
				_ = tc.ownership_clone_nonowned_string_call_arg(fn_name, param_idx, suffix, tail_id, expected)
			}
		}
		return true
	}
	if node.kind == .match_stmt {
		for i in 1 .. node.children_count {
			tail_id := tc.branch_tail_expr_id(tc.a.child(&node, i))
			if tc.valid_node_id(tail_id) && unalias_type(tc.resolve_type(tail_id)) is String {
				_ = tc.ownership_clone_nonowned_string_call_arg(fn_name, param_idx, suffix, tail_id, expected)
			}
		}
		return true
	}
	return false
}

fn (tc &TypeChecker) ownership_call_arg_reads_receiver_storage(node flat.Node, info CallInfo, arg_id flat.NodeId, expected Type) bool {
	if !info.has_receiver || node.children_count == 0 || info.params.len == 0 || expected is Void
		|| expected is Pointer {
		return false
	}
	fn_node := tc.a.child_node(&node, 0)
	if fn_node.kind != .selector || fn_node.children_count == 0 {
		return false
	}
	recv_id := tc.a.child(fn_node, 0)
	receiver_is_retained := info.params[0] is Pointer
		|| tc.ownership_method_keeps_receiver(fn_node.value)
		|| tc.ownership_array_builtin_keeps_receiver(recv_id, fn_node.value)
		|| tc.ownership_map_builtin_keeps_receiver(recv_id, fn_node.value)
		|| tc.ownership_string_builtin_keeps_receiver(recv_id, fn_node.value)
	if !receiver_is_retained {
		return false
	}
	recv_name := tc.ownership_expr_ident_name(recv_id)
	arg_name := tc.ownership_expr_ident_name(arg_id)
	if recv_name.len == 0 || arg_name.len == 0
		|| !ownership_storage_keys_overlap(recv_name, arg_name)
		|| tc.ownership_expr_has_index_projection(arg_id)
		|| tc.ownership_expr_borrows_storage(arg_id) {
		return false
	}
	return tc.ownership_type_requires_destruction(tc.resolve_type(arg_id))
}

// ownership_prepare_receiver_alias_arg_clone records the same explicit clone-or-reject
// decision for directly held receiver fields that overlap a retained method receiver.
fn (mut tc TypeChecker) ownership_prepare_receiver_alias_arg_clone(node flat.Node, info CallInfo, arg_id flat.NodeId, expected Type) bool {
	if !tc.ownership_call_arg_reads_receiver_storage(node, info, arg_id, expected) {
		return false
	}
	arg_type := tc.resolve_type(arg_id)
	if bad_type := tc.ownership_default_clone_missing_method(arg_type) {
		tc.record_error(.call_arg_mismatch, 'cannot copy receiver-aliased `${arg_type.name()}` value: `${bad_type}` requires ownership destruction but has no compatible `clone()` method; implement `IClone` or use a pointer', arg_id)
		return true
	}
	tc.ownership_state().receiver_alias_clone_reads[int(arg_id)] = true
	return true
}

fn (tc &TypeChecker) ownership_expr_has_index_projection(id flat.NodeId) bool {
	mut cur := id
	for tc.valid_node_id(cur) {
		node := tc.a.nodes[int(cur)]
		if node.kind == .index && node.value != 'range' {
			return true
		}
		if node.kind in [.selector, .index, .paren, .cast_expr, .expr_stmt]
			&& node.children_count > 0 {
			cur = tc.a.child(&node, 0)
			continue
		}
		break
	}
	return false
}

fn (mut tc TypeChecker) ownership_consume_method_value_receiver(arg_id flat.NodeId, call_name string, pos flat.NodeId) OwnershipMethodValueReceiverResult {
	clean_id := tc.ownership_unwrap_expr(arg_id)
	if !tc.valid_node_id(clean_id) {
		return OwnershipMethodValueReceiverResult{}
	}
	node := tc.a.nodes[int(clean_id)]
	if node.kind != .selector || node.children_count == 0 || !tc.expr_is_method_value(clean_id) {
		return OwnershipMethodValueReceiverResult{}
	}
	recv_id := tc.a.child(&node, 0)
	recv_name := tc.ownership_expr_ident_name(recv_id)
	if recv_name.len == 0 {
		return OwnershipMethodValueReceiverResult{
			consumed: true
		}
	}
	info := tc.ownership_method_value_call_info(node, recv_id) or {
		return OwnershipMethodValueReceiverResult{
			consumed: true
		}
	}
	if info.params.len == 0 || tc.ownership_method_keeps_receiver(node.value) {
		return OwnershipMethodValueReceiverResult{
			consumed: true
		}
	}
	if info.params[0] is Pointer {
		if tc.ownership_storage_participates(recv_name) {
			tc.ownership_add_borrow(recv_name, call_name, pos, tc.ownership_call_param_is_mut(info.name, 0))
			return OwnershipMethodValueReceiverResult{
				consumed:    true
				borrow_name: recv_name
			}
		}
		return OwnershipMethodValueReceiverResult{
			consumed: true
		}
	}
	tc.ownership_reject_global_move(recv_name, pos, call_name, true)
	mut st := tc.ownership_state()
	if recv_name in st.owned_vars {
		tc.ownership_move_var(recv_name, call_name, pos, true, call_name, true)
	} else {
		_ := tc.ownership_move_overlapping_dynamic_storage(recv_name, call_name, pos, true, call_name, true)
	}
	return OwnershipMethodValueReceiverResult{
		consumed: true
	}
}

fn (mut tc TypeChecker) ownership_method_value_call_info(node flat.Node, recv_id flat.NodeId) ?CallInfo {
	if node.kind != .selector || node.value.len == 0 {
		return none
	}
	recv_type := tc.resolve_type(recv_id)
	for method_name in receiver_method_name_candidates(unwrap_pointer(recv_type), node.value, tc.cur_module) {
		if method_name !in tc.fn_param_types {
			continue
		}
		if !tc.method_can_be_called_on_receiver(recv_type, node.value, method_name) {
			continue
		}
		return tc.call_info(method_name, true)
	}
	if clean := struct_type_from_type(unwrap_pointer(recv_type)) {
		if info := tc.resolve_generic_struct_method(clean.source_type_id(), node.value) {
			return info
		}
	}
	return none
}

fn (mut tc TypeChecker) ownership_method_value_clones_receiver(id flat.NodeId) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.nodes[int(clean_id)]
	if node.kind != .selector || node.children_count == 0 || !tc.expr_is_method_value(clean_id) {
		return false
	}
	recv_id := tc.a.child(&node, 0)
	info := tc.ownership_method_value_call_info(node, recv_id) or { return false }
	if info.params.len == 0 || info.params[0] is Pointer {
		return false
	}
	recv_type := tc.resolve_type(recv_id)
	return tc.ownership_type_requires_destruction(recv_type)
		&& tc.ownership_default_clone_missing_method(recv_type) == none
}

fn (mut tc TypeChecker) ownership_call_param_is_mut(fn_name string, param_idx int) bool {
	if param_idx < 0 {
		return false
	}
	params := tc.ownership_state().fn_param_mut(fn_name) or { return false }
	if param_idx >= params.len {
		return false
	}
	return params[param_idx]
}

// fn_param_mut returns the parameter mutability flags of `fn_name` that this state or one
// that it observes registered.
fn (st &OwnershipState) fn_param_mut(fn_name string) ?[]bool {
	mut state := unsafe { st }
	for !isnil(state) {
		if params := state.ownership_fn_param_mut[fn_name] {
			return params
		}
		state = state.ownership_fn_param_mut_base
	}
	return none
}

// Returning &binding from a mutable guard forwards the caller's reference.
// Returning the payload by value still goes through the normal move checks.
fn (mut tc TypeChecker) ownership_returns_mut_optional_guard_ref(expr_id flat.NodeId, name string) bool {
	if tc.ownership_borrowed_name(expr_id) != name {
		return false
	}
	source := tc.ownership_borrowed_alias_source(name, true) or { return false }
	if !tc.visible_mut_param_binding_owns_name(source) {
		return false
	}
	for borrow in tc.ownership_state().borrowed_vars[source] {
		if borrow.borrower == name && borrow.is_mut
			&& tc.ownership_guard_source_for_binding(borrow.pos, name) != flat.empty_node {
			return true
		}
	}
	return false
}

// ownership_move_returned_literal_address_locals moves each owned local whose address is
// taken in a returned literal or pointer cast into the return, as `return &e` does.
// Under -autofree the result points to the local's heap storage.
fn (mut tc TypeChecker) ownership_move_returned_literal_address_locals(expr_id flat.NodeId, pos flat.NodeId) {
	if !tc.autofree_mode || !tc.valid_node_id(expr_id) {
		return
	}
	node := tc.a.nodes[int(expr_id)]
	match node.kind {
		.prefix {
			if node.op != .amp || node.children_count == 0 {
				return
			}
			child_id := tc.ownership_unwrap_expr(tc.a.child(&node, 0))
			if !tc.valid_node_id(child_id) { return }
			child := tc.a.nodes[int(child_id)]
			if child.kind == .ident {
				mut st := tc.ownership_state()
				if child.value in st.owned_vars {
					tc.ownership_move_var(child.value, st.cur_fn, pos, true, st.cur_fn, false)
				}
				return
			}
			tc.ownership_move_returned_literal_address_locals(child_id, pos)
		}
		.cast_expr {
			if node.children_count == 1 && unalias_type(tc.parse_type(node.source_value_id())) is Pointer {
				tc.ownership_move_returned_literal_address_locals(tc.a.child(&node, 0), pos)
			}
		}
		.struct_init, .assoc, .field_init, .array_literal, .array_init, .map_init, .paren {
			for i in 0 .. node.children_count {
				tc.ownership_move_returned_literal_address_locals(tc.a.child(&node, i), pos)
			}
		}
		else {}
	}
}

fn (mut tc TypeChecker) ownership_after_return(id flat.NodeId, node flat.Node) {
	if tc.ownership_effects_disabled() {
		return
	}
	mut st := tc.ownership_state()
	if st.cur_fn.len == 0 {
		return
	}
	for i in 0 .. node.children_count {
		expr_id := tc.a.child(&node, i)
		if tc.ownership_reject_sum_aggregate_return(id, expr_id) { return }
		tc.ownership_prepare_sum_return_transfer(id, expr_id)
		if returned_value_is_scalar_copy(tc.resolve_type(expr_id)) {
			continue
		}
		if tc.unsafe_depth == 0 {
			if local := tc.returned_receiver_local_storage_in_value(expr_id, []flat.NodeId{}, map[string]flat.NodeId{}) {
				tc.record_error_at(.return_mismatch, 'cannot return a reference to local storage `${local}`', expr_id, tc.a.node(expr_id).pos)
				return
			}
		}
		tc.ownership_mark_returned_value_param_projection(expr_id)
		is_string_view := tc.ownership_expr_is_string_view(expr_id)
		tc.ownership_clone_escaping_string_view(expr_id)
		// Return lowering also consumes the checker decision for borrowed projections.
		// Record it here before ownership bookkeeping examines the retained source.
		projection_action := tc.ownership_borrowed_projection_action(expr_id, expr_id)
		if projection_action == .string_view {
			continue
		}
		if projection_action == .owned_value
			|| (projection_action == .clone_value && (is_string_view
				|| (tc.autofree_mode && tc.ownership_expr_is_fixed_array_range(expr_id))
				|| tc.ownership_expr_is_smartcast_variant_ident(tc.ownership_unwrap_expr(expr_id)))) {
			st.mark_fn_return_owned(st.cur_fn)
			for slot_idx in tc.ownership_return_slot_indices(expr_id, i, '') {
				tc.ownership_add_fn_return_slot(st.cur_fn, slot_idx)
			}
			continue
		}
		// The caller frees each slot, so a second `y` of `return y, y` is a copy.
		if tc.ownership_return_repeats_owned_string(node, i) {
			st.borrowed_projection_actions[int(expr_id)] = .clone_value
			st.borrowed_projection_actions[int(tc.ownership_unwrap_expr(expr_id))] = .clone_value
			continue
		}
		// A `for mut` binding borrows its container slot, so returning it (or a field
		// of it) returns a copy, like a value read through a `mut` parameter.
		if projection_action == .clone_value && tc.ownership_expr_reads_mut_loop_binding(expr_id) {
			st.mark_fn_return_owned(st.cur_fn)
			for slot_idx in tc.ownership_return_slot_indices(expr_id, i, '') {
				tc.ownership_add_fn_return_slot(st.cur_fn, slot_idx)
			}
			continue
		}
		name := if tc.ownership_method_value_clones_receiver(expr_id) {
			''
		} else {
			direct_name := tc.ownership_expr_ident_name(expr_id)
			if direct_name.len > 0 {
				direct_name
			} else {
				tc.ownership_borrowed_name(expr_id)
			}
		}
		// A reference to caller storage does not transfer ownership of its fields.
		if name.len > 0 && (tc.current_fn_can_return_borrowed_mut_receiver(name)
			|| tc.ownership_returns_mut_optional_guard_ref(expr_id, name)) {
			return_type := unalias_type(tc.fn_context.return_type)
			payload := contextual_payload_type(return_type) or { *return_type }
			if unalias_type(payload) is Pointer {
				continue
			}
		}
		if fn_value := tc.ownership_fn_value_name_from_expr(expr_id) {
			tc.ownership_note_fn_return_fn_value(st.cur_fn, fn_value)
		} else if fn_value := tc.ownership_fn_return_fn_value_from_call(expr_id) {
			tc.ownership_note_fn_return_fn_value(st.cur_fn, fn_value)
		}
		// A direct return of &local records the owner and its descendants below.
		if name.len == 0 {
			tc.ownership_move_returned_literal_address_locals(expr_id, id)
		}
		tc.ownership_mark_return_aggregate_literal_descendants(st.cur_fn, i, '', expr_id, id)
		// A conditional of new strings makes the caller an owner only when every other `return`
		// of the function gives back a new string too.
		if tc.autofree_mode && tc.ownership_type_returns_string(tc.fn_context.return_type)
			&& !st.fresh_string_returns[st.cur_fn]
			&& tc.ownership_fresh_string_conditional(expr_id) {
			continue
		}
		tc.ownership_move_conditional_return_sources(st.cur_fn, i, expr_id, id)
		if tc.ownership_move_autofree_returned_call_source(st.cur_fn, i, expr_id, id) {
			continue
		}
		if tc.ownership_mark_return_from_array_element_method(st.cur_fn, i, expr_id, id) {
			continue
		}
		if tc.autofree_mode {
			tc.ownership_autofree_move_returned_call_args(expr_id, i, id)
		}
		if tc.autofree_mode && name.contains('.')
			&& tc.ownership_type_requires_destruction(tc.resolve_type(expr_id))
			&& !tc.sum_escape_has_pointer_variant(tc.resolve_type(expr_id)) {
			mut base_name := name.all_before_last('.')
			// A field of a field (`o.mid.leaf`) belongs to the local `o`, which the function
			// would free whole, also when `o.mid` is tracked as an owner of its own.
			root_name := name.all_before('.')
			if base_name != root_name && !name.contains('[') && root_name in st.owned_vars {
				base_name = root_name
				tc.ownership_forget_descendants(root_name)
			}
			// The first slot moves the local, so a later slot finds it among the moved ones.
			shares_field := (base_name in st.owned_vars || base_name in st.moved_vars)
				&& (tc.ownership_return_shares_local_field(base_name, expr_id, id)
					|| tc.ownership_return_clones_inherited_field(base_name, expr_id))
			if shares_field {
				st.borrowed_projection_actions[int(expr_id)] = .clone_value
				st.borrowed_projection_actions[int(tc.ownership_unwrap_expr(expr_id))] = .clone_value
			}
			if shares_field || base_name in st.owned_vars {
				st.mark_fn_return_owned(st.cur_fn)
				for slot_idx in tc.ownership_return_slot_indices(expr_id, i, '') {
					tc.ownership_add_fn_return_slot(st.cur_fn, slot_idx)
				}
				if base_name !in st.owned_vars { continue }
				// When the local has other fields to free that the return does not give, or
				// the return gives a field twice, a returned string field is a copy and the
				// function frees the local.
				if unalias_type(tc.resolve_type(expr_id)) is String
					&& tc.ownership_return_copies_local_fields(base_name, expr_id, id) {
					st.borrowed_projection_actions[int(expr_id)] = .clone_value
					st.borrowed_projection_actions[int(tc.ownership_unwrap_expr(expr_id))] = .clone_value
					continue
				}
				tc.ownership_move_var(base_name, st.cur_fn, id, true, st.cur_fn, false)
				continue
			}
		}
		if source := tc.ownership_autofree_guard_source(name) {
			if tc.ownership_move_var_result(source, st.cur_fn, id, true, st.cur_fn, false) {
				st.mark_fn_return_owned(st.cur_fn)
				for slot_idx in tc.ownership_return_slot_indices(expr_id, i, '') {
					tc.ownership_add_fn_return_slot(st.cur_fn, slot_idx)
				}
				continue
			}
		}
		// A guard binding of storage that the function doesn't own (`if v := p.f`) still
		// belongs to that storage, so the caller gets a copy. So does a closure capture,
		// which stays in the closure context for later calls, and a local already stored
		// in a field or an element (`f.value = value`).
		if tc.ownership_return_clones_borrowing_guard(name, expr_id)
			|| tc.ownership_return_clones_sum_cast_of_borrowing_guard(expr_id)
			|| tc.ownership_return_clones_closure_capture(name, expr_id)
			|| tc.ownership_return_clones_stored_local(name, expr_id) {
			st.mark_fn_return_owned(st.cur_fn)
			for slot_idx in tc.ownership_return_slot_indices(expr_id, i, '') {
				tc.ownership_add_fn_return_slot(st.cur_fn, slot_idx)
			}
			continue
		}
		// Under -autofree, globals outlive the function. When another return gives
		// the caller fresh owned storage, returning a global must give a copy too,
		// otherwise the caller would release the global's own buffer.
		if tc.autofree_mode && name.len > 0 && tc.ident_is_global_binding(name)
			&& st.ownership_fns[st.cur_fn]
			&& tc.ownership_type_requires_destruction(tc.resolve_type(expr_id)) {
			st.borrowed_projection_actions[int(expr_id)] = .clone_value
			st.borrowed_projection_actions[int(tc.ownership_unwrap_expr(expr_id))] = .clone_value
			continue
		}
		if name.len > 0 {
			tc.ownership_reject_global_move(name, expr_id, st.cur_fn, true)
			return_slots := tc.ownership_return_slot_indices(expr_id, i, '')
			if name in st.owned_vars {
				// Moving descendants first makes the aggregate overlap with an already moved
				// value. Transfer the base once, then clear its descendants while preserving
				// their return metadata for callers.
				descendants := tc.ownership_owned_descendant_names(name)
				if tc.ownership_move_var_result(name, st.cur_fn, id, true, st.cur_fn, false) {
					// A moved local may borrow a map on another path. Preserve the
					// prescan's decision regardless of the order bodies are checked.
					if !tc.autofree_mode || unalias_type(tc.fn_context.return_type) !is Map
						|| tc.a.node(expr_id).kind != .ident {
						st.mark_fn_return_owned(st.cur_fn)
						for slot_idx in return_slots {
							tc.ownership_add_fn_return_slot(st.cur_fn, slot_idx)
						}
					}
					for source_name in descendants {
						suffix := source_name[name.len..]
						type_name := tc.ownership_type_name_for_var(source_name)
						// Any element (out[*]) of the returned value is already owned
						// with the value. A summary would make the caller own only
						// that element, and leak the rest of the value.
						if tc.autofree_mode && suffix.starts_with('[*]') {
							st.owned_vars.delete(source_name)
							st.owned_var_types.delete(source_name)
							st.moved_vars.delete(source_name)
							continue
						}
						for slot_idx in return_slots {
							tc.ownership_add_fn_return_descendant(st.cur_fn, slot_idx, suffix, type_name)
						}
						st.owned_vars.delete(source_name)
						st.owned_var_types.delete(source_name)
						st.moved_vars.delete(source_name)
					}
				}
			} else {
				for slot_idx in return_slots {
					tc.ownership_mark_return_owned_descendants(st.cur_fn, slot_idx, name, id)
				}
			}
		}
		if name.len > 0 && name !in st.owned_vars {
			moved_types := tc.ownership_move_overlapping_dynamic_storage(name, st.cur_fn, id, true, st.cur_fn, false)
			if moved_types.len > 0 {
				st.mark_fn_return_owned(st.cur_fn)
				for slot_idx in tc.ownership_return_slot_indices(expr_id, i, '') {
					tc.ownership_add_fn_return_slot(st.cur_fn, slot_idx)
				}
			}
		}
		if tc.ownership_expr_creates_owned_value(expr_id)
			|| tc.ownership_sum_value_creates_owner(expr_id, tc.fn_context.return_type)
			|| tc.ownership_expr_is_owned_clone_call(expr_id)
			|| tc.ownership_type_is_owned(tc.resolve_type(expr_id)) {
			st.mark_fn_return_owned(st.cur_fn)
			call_name := tc.ownership_call_name(expr_id)
			for slot_idx in tc.ownership_return_slot_indices(expr_id, i, call_name) {
				tc.ownership_add_fn_return_slot(st.cur_fn, slot_idx)
			}
		}
	}
	if tc.comptime_for_body_depth > 0 {
		tc.ownership_state().path_active = false
		return
	}
	entries := tc.ownership_live_drop_entries_after_return_defers()
	st = tc.ownership_state()
	st.own_drop_records()
	return_index := st.drop_return_counts[st.cur_fn] or { 0 }
	st.drop_return_counts[st.cur_fn] = return_index + 1
	// Record every return, empty or not: presence is what lets cgen tell "no drops here"
	// from "this return is not one the checker saw".
	st.drop_at_return_nodes['${st.cur_fn}\x01${tc.ownership_drop_source_file()}\x01${int(id)}'] = entries
	if entries.len > 0 {
		st.drop_at_returns['${st.cur_fn}\x01${tc.ownership_drop_source_file()}\x01${return_index}'] = entries
		tc.ownership_note_drop_types(st.cur_fn, entries)
	}
	tc.ownership_state().path_active = false
}

// ownership_autofree_move_returned_call_args moves the owned local that `return error(message)`
// or `return error_with_code(message, code)` stores in the returned error. Under `-autofree` a
// call doesn't move its arguments, so without this the local would be dropped at the return
// while the error still holds it. Only these builtins are certain to keep their argument as
// it is: the return analysis only knows which arguments may flow into another function's
// result, and moving all of them would leak the ones that don't (`choose(a, b)` returns only
// one).
fn (mut tc TypeChecker) ownership_autofree_move_returned_call_args(expr_id flat.NodeId, slot_idx int, pos flat.NodeId) {
	if !tc.ownership_call_is_builtin_error_ctor(tc.ownership_unwrap_expr(expr_id), tc.cur_module) {
		return
	}
	mut st := tc.ownership_state()
	for arg_id in tc.ownership_call_result_source_args(expr_id) {
		arg_name := tc.ownership_expr_ident_name(arg_id)
		if arg_name.len == 0 || arg_name !in st.owned_vars {
			continue
		}
		if !tc.ownership_move_var_result(arg_name, st.cur_fn, pos, true, st.cur_fn, false) {
			continue
		}
		st.mark_fn_return_owned(st.cur_fn)
		for return_slot in tc.ownership_return_slot_indices(expr_id, slot_idx, '') {
			tc.ownership_add_fn_return_slot(st.cur_fn, return_slot)
		}
	}
}

fn (mut tc TypeChecker) ownership_record_propagation_drops() {
	if tc.ownership_effects_disabled() {
		return
	}
	mut st := tc.ownership_state()
	if st.cur_fn.len == 0 || tc.comptime_for_body_depth > 0 {
		return
	}
	return_type := unalias_type(tc.fn_context.return_type)
	// The generated failure return runs defers before subsequent lexical scopes.
	// Record their nested scopes in the same order as an explicit return does.
	entries := if return_type is OptionType || return_type is ResultType {
		tc.ownership_live_drop_entries_after_return_defers()
	} else {
		tc.ownership_live_drop_entries()
	}
	st = tc.ownership_state()
	st.own_drop_records()
	index := st.drop_propagation_counts[st.cur_fn] or { 0 }
	st.drop_propagation_counts[st.cur_fn] = index + 1
	if entries.len > 0 {
		st.drop_at_propagations['${st.cur_fn}\x01${tc.ownership_drop_source_file()}\x01${index}'] = entries
		tc.ownership_note_drop_types(st.cur_fn, entries)
	}
}

fn (mut tc TypeChecker) ownership_mark_return_from_array_element_method(fn_name string, slot_idx int, expr_id flat.NodeId, pos flat.NodeId) bool {
	if fn_name == '' || slot_idx < 0 {
		return false
	}
	call_id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(call_id) {
		return false
	}
	node := tc.a.nodes[int(call_id)]
	if node.kind != .call || node.children_count == 0 {
		return false
	}
	fn_node := tc.a.child_node(&node, 0)
	if fn_node.kind != .selector || fn_node.children_count == 0 {
		return false
	}
	method := fn_node.value
	if method !in ['first', 'last', 'pop', 'pop_left'] {
		return false
	}
	recv_id := tc.a.child(fn_node, 0)
	if _ := tc.ownership_cloned_array_accessor_elem_type(recv_id, method) {
		mut st := tc.ownership_state()
		for return_slot in tc.ownership_return_slot_indices(expr_id, slot_idx, '') {
			tc.ownership_add_fn_return_slot(fn_name, return_slot)
		}
		st.mark_fn_return_owned(fn_name)
		return true
	}
	if unwrap_pointer(tc.resolve_type(recv_id)) !is Array {
		return false
	}
	array_name := tc.ownership_expr_ident_name(recv_id)
	if array_name.len == 0 {
		return false
	}
	source_key := tc.ownership_array_element_method_source_key(array_name, method)
	if source_key.len == 0 {
		return false
	}
	mut marked := false
	mut st := tc.ownership_state()
	for return_slot in tc.ownership_return_slot_indices(expr_id, slot_idx, '') {
		for source_name in tc.ownership_owned_descendant_names(source_key) {
			suffix := source_name[source_key.len..]
			type_name := tc.ownership_type_name_for_var(source_name)
			if tc.ownership_move_var_result(source_name, fn_name, pos, true, fn_name, false) {
				tc.ownership_add_fn_return_descendant(fn_name, return_slot, suffix, type_name)
				marked = true
			}
		}
		if source_key in st.owned_vars {
			if tc.ownership_move_var_result(source_key, fn_name, pos, true, fn_name, false) {
				tc.ownership_add_fn_return_slot(fn_name, return_slot)
				st.mark_fn_return_owned(fn_name)
				marked = true
			}
		} else {
			moved_types := tc.ownership_move_overlapping_dynamic_storage(source_key, fn_name, pos, true, fn_name, false)
			if moved_types.len > 0 {
				tc.ownership_add_fn_return_slot(fn_name, return_slot)
				st.mark_fn_return_owned(fn_name)
				marked = true
			}
		}
	}
	if marked {
		st.mark_fn_return_owned(fn_name)
	}
	tc.ownership_update_array_length_after_element_method(array_name, method)
	tc.ownership_clear_removed_array_element_after_method(array_name, source_key, method)
	return marked
}

// A call that returns its sole aliased argument transfers a local owner's storage
// when the call itself is returned. The local must not be dropped before its caller uses it.
fn (mut tc TypeChecker) ownership_move_autofree_returned_call_source(fn_name string, slot_idx int, expr_id flat.NodeId, pos flat.NodeId) bool {
	if !tc.autofree_mode { return false }
	call_id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(call_id) { return false }
	call := tc.a.node(call_id)
	if call.kind != .call || tc.ownership_expr_is_owned_clone_call(call_id) { return false }
	call_name := tc.ownership_call_name(call_id)
	params := tc.ownership_state().ownership_fn_returns_param[call_name]
	if params.len != 1 { return false }
	arg_id := tc.ownership_call_arg_for_return_param(call_id, call, params[0]) or { return false }
	arg_name := tc.ownership_expr_ident_name(arg_id)
	mut st := tc.ownership_state()
	if arg_name !in st.owned_vars || !tc.ownership_type_requires_destruction(tc.resolve_type(call_id)) {
		return false
	}
	if !tc.ownership_move_var_result(arg_name, fn_name, pos, true, fn_name, false) { return false }
	st.mark_fn_return_owned(fn_name)
	for return_slot in tc.ownership_return_slot_indices(expr_id, slot_idx, '') {
		tc.ownership_add_fn_return_slot(fn_name, return_slot)
	}
	return true
}

fn (mut tc TypeChecker) ownership_move_conditional_return_sources(fn_name string, slot_idx int, expr_id flat.NodeId, pos flat.NodeId) bool {
	if fn_name == '' || slot_idx < 0 {
		return false
	}
	cond_id := tc.ownership_sum_wrapped_value(expr_id, tc.resolve_type(expr_id))
	if !tc.valid_node_id(cond_id) {
		return false
	}
	cond_node := tc.a.nodes[int(cond_id)]
	if cond_node.kind !in [.if_expr, .match_stmt, .or_expr] {
		return false
	}
	tmp_name := '${fn_name}__return_conditional_${slot_idx}_${int(pos)}'
	mut moved_sources := []OwnershipConditionalMoveSource{}
	mut st := tc.ownership_state()
	// The callers of a function that returns new strings free this result too, so it cannot
	// be a parameter or another string that the function does not own. A fn literal has no
	// summary that tells its callers about a returned parameter.
	prev_copied := st.copied_conditional_result
	st.copied_conditional_result = tc.autofree_mode && !tc.ownership_cur_fn_is_manualfree()
		&& tc.ownership_type_is_string(tc.resolve_type(cond_id))
		&& (slot_idx in (st.ownership_fn_return_slots[fn_name] or { []int{} })
			|| tc.ownership_fn_literal_node(fn_name) != none)
	mut marked := tc.ownership_collect_conditional_result(tmp_name, cond_id, tc.resolve_type(cond_id), pos, mut moved_sources)
	st.copied_conditional_result = prev_copied
	for move in moved_sources {
		tc.ownership_reject_global_move(move.source, pos, fn_name, true)
		if tc.ownership_move_var_result(move.source, fn_name, pos, true, fn_name, false) {
			st.mark_fn_return_owned(fn_name)
			type_name := tc.ownership_type_name_for_var(move.source)
			for return_slot in tc.ownership_return_slot_indices(expr_id, slot_idx, '') {
				if move.target_suffix.len == 0 {
					tc.ownership_add_fn_return_slot(fn_name, return_slot)
				} else {
					tc.ownership_add_fn_return_descendant(fn_name, return_slot, move.target_suffix, type_name)
				}
			}
			marked = true
		}
	}
	if tmp_name in st.owned_vars {
		st.mark_fn_return_owned(fn_name)
		for return_slot in tc.ownership_return_slot_indices(expr_id, slot_idx, '') {
			tc.ownership_add_fn_return_slot(fn_name, return_slot)
		}
		marked = true
	}
	for owned_name in tc.ownership_owned_descendant_names(tmp_name) {
		suffix := owned_name[tmp_name.len..]
		type_name := tc.ownership_type_name_for_var(owned_name)
		for return_slot in tc.ownership_return_slot_indices(expr_id, slot_idx, '') {
			tc.ownership_add_fn_return_descendant(fn_name, return_slot, suffix, type_name)
		}
		marked = true
	}
	tc.ownership_clear_temp_storage(tmp_name)
	tc.ownership_flush_value_branch_moves()
	return marked
}

fn (mut tc TypeChecker) ownership_mark_return_owned_descendants(fn_name string, slot_idx int, source_prefix string, pos flat.NodeId) bool {
	if fn_name == '' || slot_idx < 0 || source_prefix == '' {
		return false
	}
	mut moved_any := false
	for source_name in tc.ownership_owned_descendant_names(source_prefix) {
		suffix := source_name[source_prefix.len..]
		type_name := tc.ownership_type_name_for_var(source_name)
		if tc.ownership_move_var_result(source_name, fn_name, pos, true, fn_name, false) {
			tc.ownership_add_fn_return_descendant(fn_name, slot_idx, suffix, type_name)
			moved_any = true
		}
	}
	return moved_any
}

fn (mut tc TypeChecker) ownership_consume_expr(expr_id flat.NodeId, target string, at flat.NodeId) {
	if tc.ownership_effects_disabled() {
		return
	}
	typ := tc.resolve_type(expr_id)
	if unwrap_pointer(typ) != typ {
		return
	}
	if tc.ownership_consume_array_element_method_result(expr_id, target, at)
		|| returned_value_is_scalar_copy(typ) {
		return
	}
	// Discarding a loop view binding neither copies nor drops the container slot.
	if target == 'blank identifier' && tc.ownership_name_is_loop_view_binding(tc.ownership_expr_ident_name(expr_id)) {
		return
	}
	// A consumer of retained storage receives an independent clone. If cloning is not
	// available, report the error while still keeping the source owned.
	if tc.ownership_borrowed_projection_action(expr_id, at) != .not_borrowed {
		return
	}
	mut st := tc.ownership_state()
	name := tc.ownership_expr_ident_name(expr_id)
	if name.len == 0 {
		_ := tc.ownership_consume_conditional_expr(expr_id, target, at)
		return
	}
	tc.ownership_reject_global_move(name, at, target, false)
	if target != 'blank identifier'
		&& tc.ownership_store_clones_moved_local('', expr_id, name, at) {
		return
	}
	if moved := tc.ownership_moved_conflict(name) {
		tc.ownership_report_moved(moved.name, moved.info, at)
		return
	}
	if source := tc.ownership_autofree_guard_source(name) {
		tc.ownership_move_var(source, target, at, false, '', false)
		return
	}
	if name !in st.owned_vars {
		_ := tc.ownership_move_overlapping_dynamic_storage(name, target, at, false, '', false)
		_ := tc.ownership_consume_owned_descendants(name, target, at)
		return
	}
	if target != 'blank identifier' && tc.ownership_clone_autofree_inner_move(expr_id, name) {
		return
	}
	tc.ownership_move_var(name, target, at, false, '', false)
}

// ownership_consume_stored_expr consumes a value stored through the mutable borrow
// `borrower` into `target`. The values of struct literal fields move into the stored
// struct, so their locals must not be dropped again at scope exit. A struct update keeps
// its base, and a field read from `borrower` itself stays in the storage it replaces;
// assignment lowering keeps such reused fields instead of dropping them.
fn (mut tc TypeChecker) ownership_consume_stored_expr(expr_id flat.NodeId, target string, borrower string, at flat.NodeId) {
	id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(id) {
		tc.ownership_consume_expr(expr_id, target, at)
		return
	}
	node := tc.a.nodes[int(id)]
	if node.kind !in [.struct_init, .assoc] {
		name := tc.ownership_expr_ident_name(id)
		if ownership_storage_key_is_descendant(name, borrower) {
			return
		}
		tc.ownership_consume_expr(expr_id, target, at)
		return
	}
	first := if node.kind == .assoc { 1 } else { 0 }
	for i in first .. node.children_count {
		field := tc.a.child_node(&node, i)
		if field.kind != .field_init || field.children_count == 0 {
			continue
		}
		field_target := if field.value.len > 0 { '${target}.${field.value}' } else { target }
		tc.ownership_consume_stored_expr(tc.a.child(field, 0), field_target, borrower, at)
	}
}

// A local owned outside a branch or loop and moved inside it is moved on only some
// paths, or more than once. The merged state cannot drop a value that only some
// paths moved (it stays both owned and moved), and a second iteration would hand
// out the same storage again. Under -autofree, give the consumer an independent
// clone instead, so the source keeps its ordinary scope-exit drop on every path.
// A string that a later statement reads again is cloned too: its new owner may free
// it before that read, or a second store would share it. So is a string that a pointer
// to the local still reads.
fn (mut tc TypeChecker) ownership_clone_autofree_inner_move(id flat.NodeId, name string) bool {
	if !tc.autofree_mode || !tc.valid_node_id(id) {
		return false
	}
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) || tc.a.node(clean_id).kind != .ident
		|| tc.ownership_expr_ident_name(clean_id) != name {
		return false
	}
	st := tc.ownership_state()
	if name !in st.owned_vars {
		return false
	}
	// A local declared outside a loop and assigned in it, as in
	// `mut s := ''; for { s = f(); arr << s }`, is also read by the next iteration, whose
	// assignment frees the previous value. A `for v in m` variable is new in each iteration.
	decl_frame := if tc.ownership_reads_for_in_variable(clean_id, name) {
		-1
	} else {
		tc.ownership_decl_frame_index(name)
	}
	mut owned_outside := false
	for group in st.branch_groups {
		if group.base.cur_fn != st.cur_fn {
			continue
		}
		if name in group.base.owned_vars || (group.is_loop && decl_frame >= 0
			&& decl_frame < group.base.scope_frames.len) {
			owned_outside = true
			break
		}
	}
	if tc.ownership_cur_fn_is_manualfree() {
		return false
	}
	typ := tc.resolve_type(clean_id)
	clean := unalias_type(typ)
	if !owned_outside && (clean !is String
		|| (!tc.ownership_moved_local_read_later(clean_id, name)
			&& tc.ownership_borrow_conflict(name, clean_id) == none)) {
		return false
	}
	if clean is OptionType || clean is ResultType || !tc.ownership_type_requires_destruction(typ)
		|| (clean !is String && tc.ownership_drop_target_for_type_name(typ.source_type_id()) != none
			&& !tc.ownership_custom_drops_have_clone(typ))
		|| tc.ownership_borrowed_copy_missing_clone(clean_id, typ) != none {
		return false
	}
	mut actions := tc.ownership_state()
	actions.borrowed_projection_actions[int(id)] = .clone_value
	actions.borrowed_projection_actions[int(clean_id)] = .clone_value
	return true
}

// ownership_reads_for_in_variable reports whether `name`, read by `id`, is a variable that an
// enclosing `for ... in` declares.
fn (tc &TypeChecker) ownership_reads_for_in_variable(id flat.NodeId, name string) bool {
	mut child_id := id
	for {
		parent_id := tc.direct_parent_id(child_id)
		if !tc.valid_node_id(parent_id) {
			return false
		}
		parent := tc.a.node(parent_id)
		if parent.kind in [.fn_decl, .fn_literal, .lambda_expr] {
			return false
		}
		for i in 0 .. parent.children_count {
			sibling_id := tc.a.child(parent, i)
			if sibling_id == child_id {
				break
			}
			if parent.kind == .for_in_stmt && i < 2 && tc.ownership_expr_names_local(sibling_id, name) {
				return true
			}
			if tc.ownership_node_declares_local(tc.a.node(sibling_id), name) {
				return false
			}
		}
		child_id = parent_id
	}
	return false
}

fn (tc &TypeChecker) ownership_node_declares_local(node &flat.Node, name string) bool {
	if node.kind != .decl_assign {
		return false
	}
	for lhs_id in tc.multi_assign_lhs_ids(*node) {
		if tc.ownership_expr_names_local(lhs_id, name) {
			return true
		}
	}
	return false
}

// ownership_moved_local_read_later reports whether a statement after the one with `id` names
// the local `name`, or a local whose value moved to it. A `defer` block runs later wherever it is.
// In a function with a `goto`, any statement can run again after `id`, including its own.
fn (tc &TypeChecker) ownership_moved_local_read_later(id flat.NodeId, name string) bool {
	if tc.has_goto_nodes && tc.subtree_contains_kind(flat.NodeId(tc.cur_fn_node_id), .goto_stmt) {
		return true
	}
	mut names := [name]
	for i := 0; i < names.len; i++ {
		for source, moved in tc.ownership.moved_vars {
			if moved.moved_to == names[i] && source !in names { names << source }
		}
	}
	mut current := id
	for {
		parent_id := tc.direct_parent_id(current)
		if !tc.valid_node_id(parent_id) || parent_id == current { return false }
		parent := tc.a.node(parent_id)
		match parent.kind {
			.return_stmt {
				return false
			}
			.fn_decl, .fn_literal, .block, .match_branch, .for_stmt, .for_in_stmt {
				mut passed := false
				for i in 0 .. parent.children_count {
					child := tc.a.child(parent, i)
					if child == current {
						passed = true
					} else if (passed || (tc.valid_node_id(child) && tc.a.node(child).kind == .defer_stmt))
						&& tc.ownership_subtree_names_any(child, names) {
						return true
					}
				}
				if parent.kind in [.fn_decl, .fn_literal] { return false }
			}
			else {}
		}
		current = parent_id
	}
	return false
}

// ownership_subtree_names_any reports an identifier in `names` anywhere below `id`.
fn (tc &TypeChecker) ownership_subtree_names_any(id flat.NodeId, names []string) bool {
	if !tc.valid_node_id(id) { return false }
	node := tc.a.node(id)
	if node.kind == .ident && node.value in names { return true }
	for i in 0 .. node.children_count {
		if tc.ownership_subtree_names_any(tc.a.child(node, i), names) { return true }
	}
	return false
}

fn (mut tc TypeChecker) ownership_consume_owned_descendants(source_prefix string, target string, at flat.NodeId) bool {
	if source_prefix == '' {
		return false
	}
	mut moved_any := false
	for source_name in tc.ownership_owned_descendant_names(source_prefix) {
		if tc.ownership_move_var_result(source_name, target, at, false, '', false) {
			moved_any = true
		}
	}
	return moved_any
}

fn (mut tc TypeChecker) ownership_consume_conditional_expr(expr_id flat.NodeId, target string, at flat.NodeId) bool {
	id := tc.ownership_sum_wrapped_value(expr_id, tc.resolve_type(expr_id))
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind !in [.if_expr, .match_stmt, .or_expr] {
		return false
	}
	tmp_name := '${tc.ownership_state().cur_fn}__conditional_sink_${int(at)}'
	mut moved_sources := []OwnershipConditionalMoveSource{}
	mut consumed := tc.ownership_collect_conditional_result(tmp_name, id, tc.resolve_type(id), at, mut moved_sources)
	for move in moved_sources {
		tc.ownership_reject_global_move(move.source, at, target, false)
		if tc.ownership_move_var_result(move.source, target, at, false, '', false) {
			consumed = true
		}
	}
	if tmp_name in tc.ownership_state().owned_vars
		|| tc.ownership_owned_descendant_names(tmp_name).len > 0 {
		consumed = true
	}
	tc.ownership_clear_temp_storage(tmp_name)
	tc.ownership_flush_value_branch_moves()
	return consumed
}

// ownership_array_pop_source_key identifies the slot removed while evaluating a call argument.
fn (mut tc TypeChecker) ownership_array_pop_source_key(expr_id flat.NodeId) string {
	call_id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(call_id) {
		return ''
	}
	node := tc.a.nodes[int(call_id)]
	if node.kind != .call || node.children_count == 0 {
		return ''
	}
	fn_node := tc.a.child_node(&node, 0)
	if fn_node.kind != .selector || fn_node.children_count == 0
		|| fn_node.value !in ['pop', 'pop_left'] {
		return ''
	}
	recv_id := tc.a.child(fn_node, 0)
	if unwrap_pointer(tc.resolve_type(recv_id)) !is Array {
		return ''
	}
	array_name := tc.ownership_expr_ident_name(recv_id)
	if array_name == '' {
		return ''
	}
	return tc.ownership_array_element_method_source_key(array_name, fn_node.value)
}

fn (mut tc TypeChecker) ownership_consume_array_element_method_result(expr_id flat.NodeId, target string, pos flat.NodeId) bool {
	call_id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(call_id) {
		return false
	}
	node := tc.a.nodes[int(call_id)]
	if node.kind != .call || node.children_count == 0 {
		return false
	}
	fn_node := tc.a.child_node(&node, 0)
	if fn_node.kind != .selector || fn_node.children_count == 0 {
		return false
	}
	method := fn_node.value
	if method !in ['first', 'last', 'pop', 'pop_left'] {
		return false
	}
	recv_id := tc.a.child(fn_node, 0)
	if unwrap_pointer(tc.resolve_type(recv_id)) !is Array {
		return false
	}
	array_name := tc.ownership_expr_ident_name(recv_id)
	if array_name.len == 0 {
		return false
	}
	source_key := tc.ownership_array_element_method_source_key(array_name, method)
	if source_key.len == 0 {
		return false
	}
	tc.ownership_move_owned_descendants(source_key, target, pos, false, '', false)
	mut st := tc.ownership_state()
	if source_key in st.owned_vars {
		tc.ownership_reject_global_move(source_key, pos, target, false)
		tc.ownership_move_var(source_key, target, pos, false, '', false)
	} else if !tc.autofree_mode || method !in ['pop', 'pop_left']
		|| array_name !in st.owned_vars {
		_ := tc.ownership_move_overlapping_dynamic_storage(source_key, target, pos, false, '', false)
	}
	tc.ownership_update_array_length_after_element_method(array_name, method)
	tc.ownership_clear_removed_array_element_after_method(array_name, source_key, method)
	return true
}

fn (mut tc TypeChecker) ownership_mark_return_descendants_from_call(lhs_name string, fn_name string, slot_idx int, pos flat.NodeId) bool {
	if lhs_name == '' || fn_name == '' || slot_idx < 0 {
		return false
	}
	descs := tc.ownership_state().ownership_fn_return_descs[fn_name] or {
		[]OwnershipReturnDescendant{}
	}
	mut marked := false
	for desc in descs {
		if desc.slot_idx != slot_idx {
			continue
		}
		tc.ownership_mark_owned_name(lhs_name + desc.suffix, desc.type_name, pos)
		marked = true
	}
	return marked
}

fn (mut tc TypeChecker) ownership_mark_return_param_descendants_from_call(lhs_name string, call_id flat.NodeId, node flat.Node, fn_name string, slot_idx int, pos flat.NodeId) bool {
	if lhs_name == '' || fn_name == '' || slot_idx < 0 {
		return false
	}
	descs := tc.ownership_state().ownership_fn_return_param_descs[fn_name] or {
		[]OwnershipReturnParamDescendant{}
	}
	mut marked := false
	for desc in descs {
		if desc.slot_idx != slot_idx {
			continue
		}
		if tc.ownership_mark_from_return_param_descendant(lhs_name + desc.target_suffix, call_id, node, fn_name, desc, pos) {
			marked = true
		}
	}
	return marked
}

fn (mut tc TypeChecker) ownership_mark_from_return_param_descendant(target_name string, call_id flat.NodeId, node flat.Node, fn_name string, desc OwnershipReturnParamDescendant, pos flat.NodeId) bool {
	if target_name == '' || desc.param_idx < 0 {
		return false
	}
	// A prefix source does not say which storage below `source_suffix` the result aliases, so
	// it cannot hand the ownership of an exact source to the target. Leaving the target
	// unowned is conservative: at worst the returned storage leaks, it is never dropped twice.
	if desc.source_is_prefix {
		return false
	}
	source := tc.ownership_call_arg_for_return_param_source(call_id, node, desc.param_idx, desc.source_suffix) or { return false }
	arg_id := source.arg_id
	source_suffix := source.source_suffix
	if desc.target_suffix.len > 0 && !tc.ownership_call_param_is_mut(fn_name, desc.param_idx) {
		result_type := sum_escape_success_type(tc.resolve_type(call_id))
		// Owning handles can manage an independent reference using a custom destructor.
		if !tc.ownership_type_requires_destruction(result_type) {
			if projected_type := tc.returned_receiver_projection_type(result_type, desc.target_suffix) {
				if projected_type is Pointer && tc.returned_receiver_call_source_borrows_storage(call_id, arg_id)
					&& tc.ownership_mark_return_argument_loan(target_name, arg_id, source_suffix, pos, false) {
					return false
				}
			}
		}
	}
	arg_name := tc.ownership_expr_ident_name(arg_id)
	if source_suffix.len == 0 {
		if tc.ownership_mark_cloned_return_source(target_name, arg_id, pos) {
			return true
		}
		if arg_name.len == 0 {
			return tc.ownership_mark_from_return_param_source_expr(target_name, arg_id, fn_name, pos)
		}
		if arg_name in tc.ownership_state().owned_vars {
			tc.ownership_mark_owned(target_name, tc.ownership_type_for_name(arg_name, tc.resolve_type(arg_id)), pos)
			return true
		}
		if info := tc.ownership_state().moved_vars[arg_name] {
			if info.is_fn_call && info.fn_name == fn_name {
				tc.ownership_mark_owned_name(target_name, info.type_name, pos)
				return true
			}
		}
		return false
	}
	if arg_name.len == 0 {
		return tc.ownership_mark_from_return_param_arg_projection(target_name, arg_id, source_suffix, fn_name, pos)
	}
	source_name := arg_name + source_suffix
	if source_name in tc.ownership_state().owned_vars {
		tc.ownership_mark_owned_name(target_name, tc.ownership_type_name_for_var(source_name), pos)
		return true
	}
	if info := tc.ownership_state().moved_vars[source_name] {
		if info.is_fn_call && info.fn_name == fn_name {
			tc.ownership_mark_owned_name(target_name, info.type_name, pos)
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) ownership_mark_from_return_param_arg_projection(target_name string, arg_id flat.NodeId, source_suffix string, fn_name string, pos flat.NodeId) bool {
	if target_name == '' || source_suffix == '' || !tc.valid_node_id(arg_id) {
		return false
	}
	id := tc.ownership_unwrap_expr(arg_id)
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .call
		&& tc.ownership_mark_return_projection_from_call_suffix(target_name, id, source_suffix, pos) {
		return true
	}
	if source_suffix.starts_with('.') {
		field_name, rest := ownership_split_first_field_suffix(source_suffix)
		if field_name.len == 0 {
			return false
		}
		if field_id := tc.ownership_aggregate_field_expr(id, field_name) {
			if rest.len == 0 {
				return tc.ownership_mark_from_return_param_source_expr(target_name, field_id, fn_name, pos)
			}
			return tc.ownership_mark_from_return_param_arg_projection(target_name, field_id, rest, fn_name, pos)
		}
	}
	index_part, rest := ownership_split_first_index_suffix(source_suffix)
	if index_part.len > 0 {
		if elem_id := tc.ownership_aggregate_index_expr(id, index_part) {
			if rest.len == 0 {
				return tc.ownership_mark_from_return_param_source_expr(target_name, elem_id, fn_name, pos)
			}
			return tc.ownership_mark_from_return_param_arg_projection(target_name, elem_id, rest, fn_name, pos)
		}
	}
	return false
}

fn (mut tc TypeChecker) ownership_mark_from_return_param_source_expr(target_name string, expr_id flat.NodeId, fn_name string, pos flat.NodeId) bool {
	if target_name == '' || !tc.valid_node_id(expr_id) {
		return false
	}
	id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(id) {
		return false
	}
	if tc.ownership_mark_cloned_return_source(target_name, expr_id, pos) {
		return true
	}
	if tc.ownership_projection_is_string_view(expr_id, pos) {
		tc.ownership_mark_string_view(target_name, expr_id, pos)
		return false
	}
	source_name := tc.ownership_expr_ident_name(id)
	if source_name.len > 0 {
		if info := tc.ownership_state().moved_vars[source_name] {
			if (info.is_fn_call && info.fn_name == fn_name) || info.move_pos == id {
				tc.ownership_mark_owned_name(target_name, info.type_name, pos)
				return true
			}
			tc.ownership_report_moved(source_name, info, id)
			return false
		}
		if source_name in tc.ownership_state().owned_vars {
			tc.ownership_reject_global_move(source_name, pos, target_name, false)
			type_name := tc.ownership_type_name_for_var(source_name)
			if tc.ownership_move_var_result(source_name, target_name, pos, false, '', true) {
				tc.ownership_mark_owned_name(target_name, type_name, pos)
				return true
			}
		}
		moved_types := tc.ownership_move_overlapping_dynamic_storage(source_name, target_name, pos, false, '', true)
		if moved_types.len > 0 {
			tc.ownership_mark_owned_name(target_name, moved_types[0], pos)
			return true
		}
	}
	if tc.ownership_mark_from_conditional_expr(target_name, id, tc.resolve_type(id), pos) {
		return true
	}
	if tc.ownership_mark_from_call(target_name, id, pos) {
		return true
	}
	typ := tc.resolve_type(id)
	// A returned literal passed by value has already transferred its fields into
	// the call argument. The result owns the aggregate as a whole.
	node := tc.a.node(id)
	if tc.ownership_expr_creates_owned_value(id) || tc.ownership_expr_is_owned_clone_call(id)
		|| tc.ownership_type_is_owned(typ)
		|| (node.kind in [.struct_init, .assoc, .array_literal, .array_init, .map_init]
			&& tc.ownership_type_requires_destruction(typ)) {
		tc.ownership_mark_owned(target_name, typ, pos)
		return true
	}
	return false
}

fn (mut tc TypeChecker) ownership_aggregate_field_expr(id flat.NodeId, field_name string) ?flat.NodeId {
	if field_name == '' || !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.struct_init {
			init_type := tc.parse_type(node.source_value_id())
			if init_type !is Struct {
				return none
			}
			fields := tc.structs[(init_type as Struct).source_type_id()] or { []StructField{} }
			for i in 0 .. node.children_count {
				field_id := tc.a.child(&node, i)
				field := tc.a.nodes[int(field_id)]
				if field.kind != .field_init || field.children_count == 0 {
					continue
				}
				mut current_name := field.value
				if current_name.len == 0 && i < fields.len {
					current_name = fields[i].name
				}
				if current_name == field_name {
					return tc.a.child(&field, 0)
				}
			}
			if decl := tc.ownership_struct_decl_node((init_type as Struct).source_type_id()) {
				for i in 0 .. decl.children_count {
					field := tc.a.child_node(decl, i)
					if field.kind == .field_decl && field.value == field_name
						&& field.children_count > 0 {
						return tc.a.child(field, 0)
					}
				}
			}
		}
		.assoc {
			init_type := tc.resolve_type(id)
			if init_type !is Struct || node.children_count == 0 {
				return none
			}
			fields := tc.structs[(init_type as Struct).source_type_id()] or { []StructField{} }
			for i in 1 .. node.children_count {
				field_id := tc.a.child(&node, i)
				field := tc.a.nodes[int(field_id)]
				if field.kind != .field_init || field.children_count == 0 {
					continue
				}
				mut current_name := field.value
				field_idx := i - 1
				if current_name.len == 0 && field_idx < fields.len {
					current_name = fields[field_idx].name
				}
				if current_name == field_name {
					return tc.a.child(&field, 0)
				}
			}
			return tc.ownership_aggregate_field_expr(tc.a.child(&node, 0), field_name)
		}
		else {}
	}

	return none
}

fn (mut tc TypeChecker) ownership_aggregate_index_expr(id flat.NodeId, index_part string) ?flat.NodeId {
	if index_part == '' || !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.array_literal {
			idx := ownership_index_segment_int(index_part) or { return none }
			if idx >= 0 && idx < node.children_count {
				return tc.a.child(&node, idx)
			}
		}
		.array_init {
			if index_part == '[*]' {
				for i in 0 .. node.children_count {
					child_id := tc.a.child(&node, i)
					child := tc.a.nodes[int(child_id)]
					if child.kind == .field_init && child.value == 'init'
						&& child.children_count > 0 {
						return tc.a.child(&child, 0)
					}
				}
			}
			idx := ownership_index_segment_int(index_part) or { return none }
			mut elem_idx := 0
			for i in 0 .. node.children_count {
				child_id := tc.a.child(&node, i)
				child := tc.a.nodes[int(child_id)]
				if child.kind == .field_init {
					continue
				}
				if elem_idx == idx {
					return child_id
				}
				elem_idx++
			}
		}
		.map_init {
			for i := 0; i + 1 < node.children_count; i += 2 {
				key_id := tc.a.child(&node, i)
				if '[${tc.ownership_index_key_part(key_id)}]' == index_part {
					return tc.a.child(&node, i + 1)
				}
			}
		}
		else {}
	}

	return none
}

fn (mut tc TypeChecker) ownership_aggregate_projection_expr(id flat.NodeId, suffix string) ?flat.NodeId {
	if suffix == '' {
		return id
	}
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return none
	}
	if suffix.starts_with('.') {
		field_name, rest := ownership_split_first_field_suffix(suffix)
		if field_name.len == 0 {
			return none
		}
		field_id := tc.ownership_aggregate_field_expr(clean_id, field_name) or { return none }
		return tc.ownership_aggregate_projection_expr(field_id, rest)
	}
	index_part, rest := ownership_split_first_index_suffix(suffix)
	if index_part.len == 0 {
		return none
	}
	elem_id := tc.ownership_aggregate_index_expr(clean_id, index_part) or { return none }
	return tc.ownership_aggregate_projection_expr(elem_id, rest)
}

fn ownership_split_first_field_suffix(suffix string) (string, string) {
	if suffix.len < 2 || suffix[0] != `.` {
		return '', suffix
	}
	for i in 1 .. suffix.len {
		if suffix[i] == `.` || suffix[i] == `[` {
			return suffix[1..i], suffix[i..]
		}
	}
	return suffix[1..], ''
}

fn (mut tc TypeChecker) ownership_mark_return_projection_from_call(lhs_name string, rhs_id flat.NodeId, pos flat.NodeId) bool {
	projection := tc.ownership_call_projection(rhs_id) or { return false }
	if projection.suffix.len == 0 {
		return false
	}
	return tc.ownership_mark_return_projection_from_call_suffix(lhs_name, projection.call_id, projection.suffix, pos)
}

fn (mut tc TypeChecker) ownership_mark_return_projection_from_call_suffix(lhs_name string, call_id flat.NodeId, projection_suffix string, pos flat.NodeId) bool {
	call_node := tc.a.nodes[int(call_id)]
	mut fn_name := tc.ownership_call_name(call_id)
	if info := tc.resolve_call_info(call_id, call_node) {
		if info.name.len > 0 {
			fn_name = info.name
		}
	}
	if fn_name.len == 0 {
		return false
	}
	descs := tc.ownership_state().ownership_fn_return_descs[fn_name] or {
		[]OwnershipReturnDescendant{}
	}
	mut marked := false
	for desc in descs {
		if desc.slot_idx != 0 {
			continue
		}
		if desc.suffix == projection_suffix
			|| ownership_storage_keys_dynamic_overlap(desc.suffix, projection_suffix)
			|| ownership_storage_keys_dynamic_overlap(projection_suffix, desc.suffix) {
			tc.ownership_mark_owned_name(lhs_name, desc.type_name, pos)
			marked = true
			continue
		}
		if ownership_storage_key_is_descendant(desc.suffix, projection_suffix) {
			tc.ownership_mark_owned_name(lhs_name + desc.suffix[projection_suffix.len..], desc.type_name, pos)
			marked = true
		}
	}
	param_descs := tc.ownership_state().ownership_fn_return_param_descs[fn_name] or {
		[]OwnershipReturnParamDescendant{}
	}
	for desc in param_descs {
		if desc.slot_idx != 0 {
			continue
		}
		if desc.target_suffix == projection_suffix
			|| ownership_storage_keys_dynamic_overlap(desc.target_suffix, projection_suffix)
			|| ownership_storage_keys_dynamic_overlap(projection_suffix, desc.target_suffix) {
			if tc.ownership_mark_from_return_param_descendant(lhs_name, call_id, call_node, fn_name, desc, pos) {
				marked = true
			}
			continue
		}
		if ownership_storage_key_is_descendant(desc.target_suffix, projection_suffix) {
			target_name := lhs_name + desc.target_suffix[projection_suffix.len..]
			if tc.ownership_mark_from_return_param_descendant(target_name, call_id, call_node, fn_name, desc, pos) {
				marked = true
			}
		}
	}
	return marked
}

fn (tc &TypeChecker) ownership_call_projection(id flat.NodeId) ?OwnershipCallProjection {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return none
	}
	node := tc.a.nodes[int(clean_id)]
	match node.kind {
		.call {
			return OwnershipCallProjection{
				call_id: clean_id
				suffix:  ''
			}
		}
		.selector {
			if node.children_count == 0 || node.value.len == 0 || !valid_string_data(node.value) {
				return none
			}
			base := tc.ownership_call_projection(tc.a.child(&node, 0)) or { return none }
			return OwnershipCallProjection{
				call_id: base.call_id
				suffix:  base.suffix + '.${node.value}'
			}
		}
		.index {
			if node.children_count < 2 {
				return none
			}
			key_part := tc.ownership_index_key_part(tc.a.child(&node, 1))
			if key_part.len == 0 {
				return none
			}
			base := tc.ownership_call_projection(tc.a.child(&node, 0)) or { return none }
			return OwnershipCallProjection{
				call_id: base.call_id
				suffix:  base.suffix + '[${key_part}]'
			}
		}
		else {}
	}

	return none
}

fn (mut tc TypeChecker) ownership_mark_from_call(lhs_name string, rhs_id flat.NodeId, pos flat.NodeId) bool {
	if !tc.valid_node_id(rhs_id) {
		return false
	}
	if tc.ownership_mark_return_projection_from_call(lhs_name, rhs_id, pos) {
		return true
	}
	call_id := tc.ownership_unwrap_expr(rhs_id)
	if !tc.valid_node_id(call_id) {
		return false
	}
	node := tc.a.nodes[int(call_id)]
	if node.kind != .call {
		return false
	}
	if tc.ownership_expr_is_to_owned_call(call_id) {
		tc.ownership_mark_owned(lhs_name, Type(String{}), pos)
		return true
	}
	if tc.ownership_expr_is_owned_clone_call(call_id)
		|| tc.ownership_expr_is_owned_filter_call(call_id)
		|| tc.ownership_expr_is_owned_split_call(call_id)
		|| tc.ownership_expr_is_owned_map_call(call_id) {
		tc.ownership_mark_owned(lhs_name, tc.resolve_type(call_id), pos)
		return true
	}
	if tc.ownership_mark_from_array_element_method(lhs_name, node, pos) {
		return true
	}
	fn_name := tc.ownership_call_name(call_id)
	// Autofree calls borrow their arguments. Copy a returned alias before treating
	// the destination as an independent owner of the same storage.
	if tc.autofree_mode {
		if tc.ownership_builtin_fresh_copy_call(node, fn_name) {
			tc.ownership_mark_owned(lhs_name, tc.resolve_type(call_id), pos)
			return true
		}
		for param_idx in tc.ownership_state().ownership_fn_returns_param[fn_name] {
			if tc.ownership_mark_from_return_param(lhs_name, call_id, node, fn_name, param_idx, pos) {
				return true
			}
		}
	}
	if tc.ownership_interface_method_returns_owned(fn_name) {
		tc.ownership_mark_owned(lhs_name, tc.resolve_type(call_id), pos)
		return true
	}
	decl_file := tc.fn_type_files[fn_name] or { tc.cur_file }
	if tc.autofree_mode && tc.ownership_state().fresh_array_returns['${fn_name}\x01${decl_file}']
		&& tc.ownership_state().ownership_fn_returns_param[fn_name].len == 0
		&& tc.ownership_state().ownership_fn_return_param_descs[fn_name].len == 0 {
		result_type := tc.resolve_type(call_id)
		clean_result := unalias_type(result_type)
		if clean_result is Array || clean_result is Map {
			// A fresh root already owns the returned elements. Recording only those
			// descendants would lose the array's or map's backing-storage cleanup.
			tc.ownership_mark_owned(lhs_name, result_type, pos)
			return true
		}
	}
	if tc.ownership_mark_return_param_descendants_from_call(lhs_name, call_id, node, fn_name, 0, pos) {
		return true
	}
	if tc.ownership_mark_return_descendants_from_call(lhs_name, fn_name, 0, pos) {
		return true
	}
	if fn_name in tc.ownership_state().ownership_fns {
		tc.ownership_mark_owned(lhs_name, tc.resolve_type(call_id), pos)
		return true
	}
	return_param_idxs := tc.ownership_state().ownership_fn_returns_param[fn_name] or { []int{} }
	for param_idx in return_param_idxs {
		if tc.ownership_mark_from_return_param(lhs_name, call_id, node, fn_name, param_idx, pos) {
			return true
		}
	}
	return false
}

// ownership_interface_method_returns_owned is true for a method of an
// interface (such as `Op.columns`) when the method of each implementation
// returns an owned value. The dispatch has no body of its own, so it has no
// summary.
fn (mut tc TypeChecker) ownership_interface_method_returns_owned(fn_name string) bool {
	if !tc.autofree_mode || !fn_name.contains('.') || fn_name in tc.ownership_state().ownership_fns {
		return false
	}
	iface_id := flat.source_type_id(fn_name.all_before_last('.'))
	if iface_id !in tc.interface_names
		|| iface_id in [ownership_source_ierror, ownership_source_builtin_ierror] {
		return false
	}
	impls := tc.interface_impl_names(iface_id)
	if impls.len == 0 {
		return false
	}
	method := fn_name.all_after_last('.')
	// Rescan the caller when any implementation's summary changes, because an
	// implementation can be scanned after the caller.
	mut names := []string{cap: impls.len}
	for impl in impls {
		impl_name := flat.source_type_name(impl)
		name := if '${impl_name}.${method}' in tc.ownership_return_item_by_name {
			'${impl_name}.${method}'
		} else {
			'${impl_name.all_after('main.')}.${method}'
		}
		tc.ownership_record_return_dependency(name)
		names << name
	}
	st := tc.ownership_state()
	for name in names {
		if name !in st.ownership_fns {
			return false
		}
	}
	return true
}

fn (mut tc TypeChecker) ownership_mark_from_array_element_method(lhs_name string, node flat.Node, pos flat.NodeId) bool {
	if lhs_name == '' || node.children_count == 0 {
		return false
	}
	fn_node := tc.a.child_node(&node, 0)
	if fn_node.kind != .selector || fn_node.children_count == 0 {
		return false
	}
	method := fn_node.value
	if method !in ['first', 'last', 'pop', 'pop_left'] {
		return false
	}
	recv_id := tc.a.child(fn_node, 0)
	if elem_type := tc.ownership_cloned_array_accessor_elem_type(recv_id, method) {
		tc.ownership_mark_owned(lhs_name, elem_type, pos)
		return true
	}
	if unwrap_pointer(tc.resolve_type(recv_id)) !is Array {
		return false
	}
	array_name := tc.ownership_expr_ident_name(recv_id)
	if array_name.len == 0 {
		return false
	}
	source_key := tc.ownership_array_element_method_source_key(array_name, method)
	if source_key.len == 0 {
		return false
	}
	mut marked := tc.ownership_transfer_owned_descendants(source_key, lhs_name, pos)
	mut st := tc.ownership_state()
	if tc.autofree_mode && method in ['pop', 'pop_left'] {
		array_type := unwrap_pointer(tc.resolve_type(recv_id)) as Array
		if tc.ownership_type_requires_destruction(array_type.elem_type) {
			// Removal transfers the element even when its ownership is represented
			// by the whole array rather than a separately tracked slot.
			tc.ownership_mark_owned(lhs_name, array_type.elem_type, pos)
			marked = true
		}
	}
	if source_key in st.owned_vars {
		type_name := tc.ownership_type_name_for_var(source_key)
		if tc.ownership_move_var_result(source_key, lhs_name, pos, false, '', true) {
			tc.ownership_mark_owned_name(lhs_name, type_name, pos)
			marked = true
		}
	} else if marked && tc.autofree_mode && method in ['pop', 'pop_left']
		&& array_name in st.owned_vars {
		// The array no longer has the element, but it still owns its other elements and its
		// buffer. When a loop removes the elements, their positions are not known.
	} else {
		moved_types := tc.ownership_move_overlapping_dynamic_storage(source_key, lhs_name, pos, false, '', true)
		if moved_types.len > 0 {
			tc.ownership_mark_owned_name(lhs_name, moved_types[0], pos)
			marked = true
		}
	}
	tc.ownership_update_array_length_after_element_method(array_name, method)
	tc.ownership_clear_removed_array_element_after_method(array_name, source_key, method)
	return marked
}

// ownership_cloned_array_accessor_elem_type reports an ownership-bearing first/last result
// that is independently cloned instead of transferred out of its array storage.
fn (tc &TypeChecker) ownership_cloned_array_accessor_elem_type(recv_id flat.NodeId, method string) ?Type {
	if method !in ['first', 'last'] {
		return none
	}
	array_type := unwrap_pointer(tc.resolve_type(recv_id))
	if array_type is Array && tc.ownership_type_requires_destruction(array_type.elem_type) {
		if _ := tc.ownership_default_clone_missing_method(array_type.elem_type) {
			// Call checking reports the missing clone. Keep ownership recovery on the
			// rejected clone path instead of transferring a shallow array slot.
			return *array_type.elem_type
		}
		return *array_type.elem_type
	}
	return none
}

fn (mut tc TypeChecker) ownership_array_element_method_source_key(array_name string, method string) string {
	match method {
		'first', 'pop_left' {
			return '${array_name}[0]'
		}
		'last', 'pop' {
			if length := tc.ownership_state().array_lengths[array_name] {
				if length > 0 {
					return '${array_name}[${length - 1}]'
				}
			}
			return '${array_name}[*]'
		}
		else {}
	}

	return ''
}

fn (mut tc TypeChecker) ownership_update_array_length_after_element_method(array_name string, method string) {
	if method !in ['pop', 'pop_left'] {
		return
	}
	mut st := tc.ownership_state()
	if length := st.array_lengths[array_name] {
		if length > 0 {
			st.array_lengths[array_name] = length - 1
		}
	}
}

fn (mut tc TypeChecker) ownership_clear_removed_array_element_after_method(array_name string, source_key string, method string) {
	if source_key == '' || method !in ['pop', 'pop_left'] {
		return
	}
	tc.ownership_clear_descendant_state(source_key)
	mut st := tc.ownership_state()
	st.owned_vars.delete(source_key)
	st.owned_var_types.delete(source_key)
	st.moved_vars.delete(source_key)
	if method == 'pop_left' {
		tc.ownership_shift_array_elements_after_pop_left(array_name)
	}
}

fn (mut tc TypeChecker) ownership_mark_borrow_from_call_return(lhs_name string, rhs_id flat.NodeId, pos flat.NodeId) bool {
	call_id := tc.ownership_unwrap_expr(rhs_id)
	if !tc.valid_node_id(call_id) {
		return false
	}
	node := tc.a.nodes[int(call_id)]
	if node.kind != .call {
		return false
	}
	info := tc.resolve_call_info(call_id, node) or { return false }
	return_type := tc.resolve_type(call_id)
	if info.return_type !is Pointer && return_type !is Pointer {
		return false
	}
	call_name := if info.name.len > 0 { info.name } else { tc.ownership_call_name(call_id) }
	return_param_idxs := tc.ownership_state().ownership_fn_returns_param[call_name] or { []int{} }
	for param_idx in return_param_idxs {
		arg_id := tc.ownership_call_arg_for_return_param_info(node, info, param_idx) or { continue }
		if tc.ownership_call_returns_detached_array_header(call_name, param_idx, arg_id) {
			continue
		}
		if tc.ownership_mark_return_argument_loan(lhs_name, arg_id, '', pos, tc.ownership_call_param_is_mut(call_name, param_idx)) {
			return true
		}
	}
	mut borrowed := false
	for projection in tc.ownership_state().ownership_fn_return_param_descs[call_name] {
		if projection.target_suffix.len > 0 || projection.source_suffix.len == 0
			|| tc.ownership_call_param_is_mut(call_name, projection.param_idx) {
			continue
		}
		arg_id := tc.ownership_call_arg_for_return_param_info(node, info, projection.param_idx) or {
			continue
		}
		if tc.ownership_mark_return_argument_loan(lhs_name, arg_id, projection.source_suffix, pos, false) {
			borrowed = true
		}
	}
	return borrowed
}

fn (mut tc TypeChecker) ownership_mark_return_argument_loan(lhs_name string, arg_id flat.NodeId, suffix string, pos flat.NodeId, is_mut bool) bool {
	mut name := tc.ownership_borrowed_name(arg_id)
	if name.len == 0 {
		name = tc.ownership_expr_ident_name(arg_id)
	}
	if !tc.ownership_storage_participates(name) {
		return false
	}
	loan := name + suffix
	mut st := tc.ownership_state()
	if existing := st.borrowed_vars[loan] {
		if existing.any(it.borrower == lhs_name) {
			return true
		}
	}
	st.owned_vars.delete(lhs_name)
	st.owned_var_types.delete(lhs_name)
	tc.ownership_add_borrow(loan, lhs_name, pos, is_mut)
	return true
}

// An argument copied for an owning call transfers that independent copy through its return.
fn (mut tc TypeChecker) ownership_mark_cloned_return_source(target string, id flat.NodeId, pos flat.NodeId) bool {
	if !tc.ownership_expr_is_borrowed_projection(id) {
		return false
	}
	typ := tc.resolve_type(id)
	if !tc.ownership_type_requires_destruction(typ) {
		return false
	}
	tc.ownership_mark_owned(target, typ, pos)
	return true
}

fn (mut tc TypeChecker) ownership_mark_from_return_param(lhs_name string, call_id flat.NodeId, node flat.Node, fn_name string, param_idx int, pos flat.NodeId) bool {
	if param_idx < 0 {
		return false
	}
	arg_id := tc.ownership_call_arg_for_return_param(call_id, node, param_idx) or { return false }
	if tc.ownership_mark_cloned_return_source(lhs_name, arg_id, pos) {
		return true
	}
	if tc.ownership_projection_is_string_view(arg_id, pos) {
		tc.ownership_mark_string_view(lhs_name, arg_id, pos)
		return true
	}
	arg_name := tc.ownership_expr_ident_name(arg_id)
	if arg_name.len == 0 {
		return tc.ownership_mark_storage_from_expr(lhs_name, arg_id, tc.resolve_type(arg_id), pos)
	}
	if tc.autofree_mode && arg_name.len > 0 {
		return_type := if call_id == tc.ownership_state().unwrapped_call_id {
			sum_escape_success_type(tc.resolve_type(call_id))
		} else {
			tc.resolve_type(call_id)
		}
		if tc.ownership_type_requires_destruction(return_type)
			&& (tc.ownership_drop_target_for_type_name(return_type.source_type_id()) == none
				|| tc.ownership_custom_drops_have_clone(return_type))
			&& tc.ownership_borrowed_copy_missing_clone(call_id, return_type) == none {
			tc.ownership_state().borrowed_projection_actions[int(call_id)] = .clone_value
			tc.ownership_mark_owned(lhs_name, return_type, pos)
			return true
		}
	}
	if arg_name in tc.ownership_state().owned_vars {
		tc.ownership_mark_owned(lhs_name, tc.ownership_type_for_name(arg_name, tc.resolve_type(arg_id)), pos)
		return true
	}
	if info := tc.ownership_state().moved_vars[arg_name] {
		if info.is_fn_call && info.fn_name == fn_name {
			tc.ownership_mark_owned_name(lhs_name, info.type_name, pos)
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) ownership_call_arg_for_return_param(call_id flat.NodeId, node flat.Node, param_idx int) ?flat.NodeId {
	info := tc.resolve_call_info(call_id, node) or {
		arg_child_idx := param_idx + 1
		if arg_child_idx < node.children_count {
			return tc.call_arg_value(tc.a.child(&node, arg_child_idx))
		}
		return none
	}
	return tc.ownership_call_arg_for_return_param_info(node, info, param_idx)
}

fn (mut tc TypeChecker) ownership_call_arg_for_return_param_source(call_id flat.NodeId, node flat.Node, param_idx int, source_suffix string) ?OwnershipReturnParamArg {
	info := tc.resolve_call_info(call_id, node) or {
		arg_child_idx := param_idx + 1
		if arg_child_idx < node.children_count {
			return OwnershipReturnParamArg{
				arg_id:        tc.call_arg_value(tc.a.child(&node, arg_child_idx))
				source_suffix: source_suffix
			}
		}
		return none
	}
	return tc.ownership_call_arg_for_return_param_source_info(node, info, param_idx, source_suffix)
}

fn (tc &TypeChecker) ownership_call_arg_for_return_param_info(node flat.Node, info CallInfo, param_idx int) ?flat.NodeId {
	source := tc.ownership_call_arg_for_return_param_source_info(node, info, param_idx, '') or {
		return none
	}
	return source.arg_id
}

fn (tc &TypeChecker) ownership_call_arg_for_return_param_source_info(node flat.Node, info CallInfo, param_idx int, source_suffix string) ?OwnershipReturnParamArg {
	if info.has_receiver {
		if param_idx == 0 {
			fn_node := tc.a.child_node(&node, 0)
			if fn_node.kind == .selector && fn_node.children_count > 0 {
				return OwnershipReturnParamArg{
					arg_id:        tc.a.child(fn_node, 0)
					source_suffix: source_suffix
				}
			}
			return none
		}
	}
	collapsed_variadic_elem_idx := tc.collapsed_call_arg_variadic_elem_idx(node, info)
	variadic_prefix := ownership_call_arg_variadic_suffix(collapsed_variadic_elem_idx)
	field_suffix := if variadic_prefix.len > 0 && source_suffix.starts_with('${variadic_prefix}.') {
		source_suffix[variadic_prefix.len..]
	} else {
		source_suffix
	}
	if field_suffix.starts_with('.') {
		params_idx := tc.ownership_call_collapsed_struct_decl_param_idx(node, info)
		if params_idx == param_idx {
			field_name, rest := ownership_split_first_field_suffix(field_suffix)
			if field_name.len > 0 {
				for i in 1 .. node.children_count {
					arg_node := tc.a.child_node(&node, i)
					if arg_node.kind == .field_init && arg_node.value == field_name
						&& arg_node.children_count > 0 {
						return OwnershipReturnParamArg{
							arg_id:        tc.call_arg_value(tc.a.child(&node, i))
							source_suffix: rest
						}
					}
				}
			}
		}
	}
	arg_shift := tc.ownership_call_arg_shift(node, info)
	for i in 1 .. node.children_count {
		arg_node := tc.a.child_node(&node, i)
		if arg_node.kind == .field_init {
			continue
		}
		arg_value_id := tc.call_arg_value(tc.a.child(&node, i))
		arg_id := tc.spread_arg_value(arg_value_id) or { arg_value_id }
		raw_param_idx := tc.ownership_call_arg_decl_param_idx(info, i)
		type_param_idx := raw_param_idx + arg_shift
		variadic_elem_idx := tc.ownership_call_arg_variadic_elem_idx(info, type_param_idx, arg_value_id)
		target_param_idx := tc.ownership_call_arg_variadic_decl_param_idx(raw_param_idx, variadic_elem_idx)
		if target_param_idx != param_idx {
			continue
		}
		target_suffix := ownership_call_arg_variadic_suffix(variadic_elem_idx)
		if target_suffix.len > 0 {
			if source_suffix == target_suffix {
				return OwnershipReturnParamArg{
					arg_id:        arg_id
					source_suffix: ''
				}
			}
			if ownership_storage_key_is_descendant(source_suffix, target_suffix) {
				return OwnershipReturnParamArg{
					arg_id:        arg_id
					source_suffix: source_suffix[target_suffix.len..]
				}
			}
			continue
		}
		return OwnershipReturnParamArg{
			arg_id:        arg_id
			source_suffix: source_suffix
		}
	}
	return none
}

fn (tc &TypeChecker) ownership_expr_is_ownership_call(id flat.NodeId) bool {
	name := tc.ownership_call_name(id)
	return name.len > 0 && name in tc.ownership.ownership_fns
}

fn (tc &TypeChecker) ownership_expr_is_ownership_call_in_module(id flat.NodeId, module_name string) bool {
	name := tc.ownership_call_name_in_module(id, module_name)
	return name.len > 0 && name in tc.ownership.ownership_fns
}

fn (tc &TypeChecker) ownership_call_name_in_module(id flat.NodeId, module_name string) string {
	call_id := tc.ownership_unwrap_expr(id)
	idx := int(call_id)
	if idx >= 0 && idx < tc.resolved_call_set.len && tc.resolved_call_set[idx] {
		return flat.source_type_name(tc.resolved_calls[idx])
	}
	if !tc.valid_node_id(call_id) {
		return ''
	}
	node := tc.a.nodes[idx]
	if node.kind != .call || node.children_count == 0 {
		return ''
	}
	fn_node := tc.a.child_node(&node, 0)
	match fn_node.kind {
		.ident {
			if tc.ownership != unsafe { nil } {
				if mapped := tc.ownership.ownership_fn_value_vars[fn_node.value] {
					return mapped
				}
			}
			qname := ownership_qualify_name(module_name, fn_node.value)
			if qname in tc.fn_ret_types || qname in tc.ownership.ownership_fns {
				return qname
			}
			return fn_node.value
		}
		.selector {
			if fn_node.children_count > 0 {
				base_node := tc.a.child_node(fn_node, 0)
				if base_node.kind == .ident {
					if resolved_mod := tc.resolve_import_alias(base_node.value) {
						mod_name := '${resolved_mod}.${fn_node.value}'
						if mod_name in tc.fn_ret_types || mod_name in tc.ownership.ownership_fns {
							return mod_name
						}
					}
					if base_node.value == module_name {
						mod_name := '${module_name}.${fn_node.value}'
						if mod_name in tc.fn_ret_types || mod_name in tc.ownership.ownership_fns {
							return mod_name
						}
					}
				}
			}
			return fn_node.value
		}
		else {}
	}

	return ''
}

// Addressed ranges only own their header, so their bytes need a retained source owner.
fn (mut tc TypeChecker) check_ownership_addressed_string_range(id flat.NodeId, child_id flat.NodeId) {
	if tc.ownership == unsafe { nil } {
		return
	}
	range_id := tc.ownership_unwrap_expr(child_id)
	if !tc.valid_node_id(range_id) {
		return
	}
	range := tc.a.node(range_id)
	if range.kind != .index || range.value != 'range' || range.children_count == 0
		|| range.op == .gated_index {
		return
	}
	base_id := tc.a.child(range, 0)
	if tc.ownership_string_range_source_is_temporary(base_id) {
		tc.record_error_at(.assignment_mismatch, 'cannot take an addressed string range from a temporary value; assign the source to a variable first', id, tc.a.node(base_id).pos)
	}
}

fn (mut tc TypeChecker) ownership_string_range_source_is_temporary(id flat.NodeId) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.node(clean_id)
	if node.kind == .string_literal || unalias_type(tc.resolve_type(clean_id)) is Pointer {
		return false
	}
	if tc.expr_can_take_address(clean_id) {
		match node.kind {
			.array_literal, .array_init {
				return true
			}
			.selector, .index, .or_expr, .postfix {
				return tc.ownership_string_range_source_is_temporary(tc.a.child(node, 0))
			}
			.block {
				return tc.ownership_string_range_source_is_temporary(tc.a.child(node, node.children_count - 1))
			}
			else {
				return false
			}
		}
	}
	if node.kind in [.cast_expr, .as_expr] && node.children_count > 0 {
		return tc.ownership_string_range_source_is_temporary(tc.a.child(node, 0))
	}
	if node.kind == .call && node.children_count > 0 {
		fn_node := tc.a.child_node(node, 0)
		if fn_node.kind == .selector && fn_node.value == 'substr_unsafe'
			&& fn_node.children_count > 0 {
			if info := tc.resolve_call_info(clean_id, *node) {
				if info.name == 'string.substr_unsafe'
					&& tc.ownership_fn_declared_in_builtin(info.name) {
					return tc.ownership_string_range_source_is_temporary(tc.a.child(fn_node, 0))
				}
			}
		}
	}
	return true
}

fn (tc &TypeChecker) ownership_unwrap_expr(id flat.NodeId) flat.NodeId {
	mut cur := id
	for tc.valid_node_id(cur) {
		node := tc.a.nodes[int(cur)]
		if node.kind == .postfix && node.op == .not && node.children_count == 1 {
			child_id := tc.a.child(&node, 0)
			if tc.valid_node_id(child_id) && tc.a.nodes[int(child_id)].kind == .array_literal {
				// `[a, b]!` is a fixed-array literal, not result propagation. Its
				// elements participate in the same deferred ownership as `[a, b]`.
				cur = child_id
				continue
			}
		}
		if node.kind in [.paren, .expr_stmt] && node.children_count > 0 {
			next := tc.a.child(&node, 0)
			if next == cur {
				break
			}
			cur = next
			continue
		}
		break
	}
	return cur
}

fn (tc &TypeChecker) ownership_expr_is_to_owned_call(id flat.NodeId) bool {
	call_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(call_id) {
		return false
	}
	node := tc.a.nodes[int(call_id)]
	if node.kind != .call || node.children_count == 0 {
		return false
	}
	fn_node := tc.a.child_node(&node, 0)
	if fn_node.kind != .selector || fn_node.value != 'to_owned' || fn_node.children_count == 0 {
		return false
	}
	recv_id := tc.a.child(fn_node, 0)
	return tc.ownership_type_is_string(tc.resolve_type(recv_id))
		|| tc.ownership_type_is_owned(tc.resolve_type(call_id))
}

fn (mut tc TypeChecker) ownership_expr_is_owned_clone_call(id flat.NodeId) bool {
	call_id := tc.ownership_unwrap_expr(id)
	recv_id := tc.ownership_clone_receiver_id(call_id)
	return tc.valid_node_id(recv_id)
		&& tc.ownership_type_requires_destruction(tc.resolve_type(call_id))
}

// ownership_expr_creates_owned_value reports whether evaluating an expression creates a
// fresh owner rather than merely naming ownership-bearing storage.
pub fn (tc &TypeChecker) ownership_expr_creates_owned_value(id flat.NodeId) bool {
	if !tc.valid_node_id(id) { return false }
	if tc.autofree_mode {
		if tc.ownership_autofree_array_removal(id) || tc.ownership_fresh_string_conditional(id) || tc.ownership_expr_is_owned_split_call(id) {
			return true
		}
		name := tc.ownership_call_name(id)
		// These constructors return fresh character buffers through unsafe pointer
		// conversion, so their ownership is not visible to the return summary.
		if name in ['strings.repeat', 'strings.repeat_string']
			&& tc.ownership_fn_declared_in_stdlib_module(name, 'strings') {
			return true
		}
		// `[]string.join` fills a string struct built over a fresh allocation. The
		// call resolves to `[]string.join`, or to `array.join` in older lowering.
		if name in ['array.join', '[]string.join']
			&& tc.ownership_fn_declared_in_builtin('[]string.join') {
			return true
		}
		// `[]u8.bytestr` copies the bytes into a new buffer, which `tos` wraps.
		if name in ['array.bytestr', '[]u8.bytestr']
			&& tc.ownership_fn_declared_in_builtin('[]u8.bytestr') {
			return true
		}
	}
	if tc.ownership_sum_value_creates_owner(id, tc.resolve_type(id)) {
		return true
	}
	if tc.ownership_interface_box_creates_owner(id) {
		return true
	}
	if tc.ownership_expr_is_to_owned_call(id) || tc.ownership_expr_is_ownership_call(id)
		|| tc.ownership_expr_is_owned_string_range(id)
		|| tc.ownership_expr_is_owned_filter_call(id) || tc.ownership_expr_is_owned_map_call(id)
		|| (tc.autofree_mode && tc.ownership_expr_is_fixed_array_range(id)) {
		return true
	}
	call_id := tc.ownership_unwrap_expr(id)
	clone_receiver := tc.ownership_clone_receiver_id(call_id)
	return tc.valid_node_id(clone_receiver)
		&& tc.ownership_type_requires_destruction(tc.resolve_type(call_id))
}

// The builtin `.str()` of a number, `bool` or `rune` builds its text in a new buffer, or
// returns a literal whose free is a no-op, and `string.bytes()` and `string.runes()` copy the
// receiver into a new array. Their unsafe buffer reads hide this from the return summaries.
fn (tc &TypeChecker) ownership_builtin_fresh_copy_call_name(name string) bool {
	if name in ['string.bytes', 'string.runes'] {
		return tc.ownership_fn_declared_in_builtin(name)
	}
	if !name.ends_with('.str') {
		return false
	}
	return ownership_primitive_string_receiver(name.all_before_last('.'))
		&& tc.ownership_fn_declared_in_builtin(name)
}

// Calls on primitive receivers can leave the method unresolved; name it by the receiver type.
fn (tc &TypeChecker) ownership_builtin_fresh_copy_call(node flat.Node, fn_name string) bool {
	if fn_name.contains('.') {
		return tc.ownership_builtin_fresh_copy_call_name(fn_name)
	}
	if fn_name !in ['str', 'bytes', 'runes'] || node.children_count == 0 {
		return false
	}
	callee := tc.a.child_node(&node, 0)
	if callee.kind != .selector || callee.children_count == 0 {
		return false
	}
	type_name := resolve_type_name_for_method(tc.resolve_type(tc.a.child(callee, 0)))
	return type_name != 0
		&& tc.ownership_builtin_fresh_copy_call_name('${flat.source_type_name(type_name)}.${fn_name}')
}

// Removed array elements own their value independently of the shortened array.
// Unlike first/last, a pop transfers the slot instead of borrowing its storage.
fn (tc &TypeChecker) ownership_autofree_array_removal(id flat.NodeId) bool {
	if !tc.autofree_mode {
		return false
	}
	call_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(call_id) {
		return false
	}
	call := tc.a.node(call_id)
	if call.kind != .call || call.children_count != 1 {
		return false
	}
	callee := tc.a.child_node(call, 0)
	if callee.kind != .selector || callee.children_count != 1
		|| callee.value !in ['pop', 'pop_left'] {
		return false
	}
	if resolved := tc.resolved_call_name(call_id) {
		if resolved != 'array.${callee.value}' {
			return false
		}
	}
	array_type := unwrap_pointer(tc.resolve_type(tc.a.child(callee, 0)))
	return array_type is Array && tc.ownership_type_requires_destruction(array_type.elem_type)
}

// ownership_fn_returns_fresh_owned reports owned returns that do not reuse argument storage.
// Compound assignments can destroy their old operands only after such a result is evaluated.
pub fn (tc &TypeChecker) ownership_fn_returns_fresh_owned(fn_name string) bool {
	if tc.ownership == unsafe { nil } || fn_name == '' {
		return false
	}
	name := tc.fn_ownership_names[fn_name] or { fn_name }
	st := tc.ownership
	return (name in st.ownership_fns || st.ownership_fn_return_descs[name].len > 0)
		&& st.ownership_fn_returns_param[name].len == 0
		&& st.ownership_fn_return_params[name].len == 0
		&& st.ownership_fn_return_param_descs[name].len == 0
}

// ownership_fn_returns_fresh_string reports whether every return of the function `fn_name`
// is a literal or a string allocated by the return expression, such as a concatenation.
// The result is then independent of the arguments and of any retained storage.
pub fn (tc &TypeChecker) ownership_fn_returns_fresh_string(fn_name string) bool {
	if tc.ownership == unsafe { nil } || fn_name == '' {
		return false
	}
	name := tc.fn_ownership_names[fn_name] or { fn_name }
	return tc.ownership.fresh_string_returns[name]
		|| (tc.ownership.option_strings_owned && tc.ownership.option_string_returns[name])
}

// ownership_string_interp_allocates reports whether the interpolation `id` always builds a
// new string. A single part lowers to the part itself: a borrowed string, or a `str()` result
// that may return a field. Only the builtin `str()` of a number, `bool` or `rune` makes a single
// part new storage (or a literal, whose free is a no-op). Literal text that still holds `${`
// can be the nested `match`/`if` form, which lowers to a branch value.
pub fn (tc &TypeChecker) ownership_string_interp_allocates(id flat.NodeId) bool {
	if !tc.valid_node_id(id) { return false }
	node := tc.a.node(id)
	if node.kind != .string_interp || node.children_count == 0 { return false }
	if node.children_count == 1 {
		mut part_id := tc.a.child(node, 0)
		mut part := tc.a.node(part_id)
		if part.kind == .directive && part.value_text() == 'string_interp_format'
			&& part.children_count > 0 {
			// A formatted part formats its value into new storage (or returns
			// a borrowed string part unchanged); judge the value, not the format.
			part_id = tc.a.child(part, 0)
			part = tc.a.node(part_id)
		}
		if part.kind in [.string_literal, .directive] { return false }
		return tc.ownership_interp_part_str_is_new(tc.resolve_type(part_id), 0)
	}
	for i in 0 .. node.children_count {
		part := tc.a.child_node(node, i)
		if part.kind == .string_literal && part.value_text().contains('\${') { return false }
	}
	return true
}

// ownership_interp_part_str_is_new reports whether interpolating a single value of `typ` calls a
// builtin `str()` that allocates or returns a literal: a number, `bool` or `rune`, or a pointer,
// which prints its address, `nil`, or a new `&` prefixed text. An alias counts as its base type
// unless it, or an alias in its chain, declares its own `str()`, which may return borrowed text.
fn (tc &TypeChecker) ownership_interp_part_str_is_new(typ Type, depth int) bool {
	if depth > 16 { return false }
	match typ {
		Primitive, Rune, ISize, USize {
			return true
		}
		Alias {
			if resolve_type_name_for_method(typ) == 0 { return false }
			for name in receiver_method_name_candidates(typ, 'str', '') {
				if name in tc.fn_ret_types { return false }
			}
			return tc.ownership_interp_part_str_is_new(*typ.base_type, depth + 1)
		}
		Pointer {
			return true
		}
		else {
			return false
		}
	}
}

// A conditional string can be dropped when every value arm produces an allocation
// or a literal, whose free method is a no-op. A borrowed arm must retain its source.
// A `!` propagation owns its success value when the source call returns fresh
// strings: the error path leaves the destination unset and returns.
fn (tc &TypeChecker) ownership_fresh_string_conditional(id flat.NodeId) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) { return false }
	node := tc.a.node(clean_id)
	if node.kind == .or_expr && node.value == '!' {
		if node.children_count == 0 { return false }
		source_id := tc.ownership_unwrap_expr(tc.a.child(node, 0))
		if !tc.valid_node_id(source_id) { return false }
		if tc.a.node(source_id).kind != .call { return false }
		// The prescan has only the last name of an unresolved callee, which is not proof.
		if tc.ownership.fresh_string_prescan_fn != '' { return false }
		return tc.ownership_fn_returns_fresh_string(tc.ownership_call_name(source_id))
	}
	// `f() or { ... }` owns its value when f returns fresh strings and the `or` block
	// yields a literal or a fresh string.
	if node.kind == .or_expr && tc.ownership.option_strings_owned {
		return tc.ownership_unwrapped_fresh_string(clean_id)
	}
	if node.kind == .match_stmt {
		return tc.ownership_fresh_string_match(node)
	}
	if node.kind != .if_expr || node.children_count < 3 { return false }
	return tc.ownership_fresh_string_branch(tc.a.child(node, 1))
		&& tc.ownership_fresh_string_branch(tc.a.child(node, 2))
}

// ownership_fresh_string_match reports a `match` expression whose every branch
// yields an allocation or a literal. A `match` that is a value must be
// exhaustive, so each input has one of those values.
fn (tc &TypeChecker) ownership_fresh_string_match(node flat.Node) bool {
	if node.children_count < 2 { return false }
	for i in 1 .. node.children_count {
		branch_id := tc.a.child(&node, i)
		if !tc.valid_node_id(branch_id) { return false }
		branch := tc.a.nodes[int(branch_id)]
		if branch.kind != .match_branch { return false }
		tail_id := tc.branch_tail_expr_id(branch_id)
		if !tc.valid_node_id(tail_id) || !tc.ownership_fresh_string_branch(tail_id) {
			return false
		}
	}
	return true
}

fn (tc &TypeChecker) ownership_fresh_string_branch(id flat.NodeId) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) { return false }
	node := tc.a.node(clean_id)
	match node.kind {
		.string_literal { return true }
		.string_interp { return tc.ownership_string_interp_allocates(clean_id) }
		.block {
			return node.children_count > 0
				&& tc.ownership_fresh_string_branch(tc.a.child(node, node.children_count - 1))
		}
		.if_expr, .match_stmt { return tc.ownership_fresh_string_conditional(clean_id) }
		.call {
			if tc.ownership != unsafe { nil } && tc.ownership.fresh_string_prescan_fn != '' {
				return tc.ownership_prescan_fresh_string_branch_call(node)
			}
			return tc.ownership_type_is_string(tc.resolve_type(clean_id))
				&& tc.ownership_expr_creates_owned_value(clean_id)
		}
		else { return false }
	}
}

// ownership_prescan_fresh_string_branch_call reports a call of a function that returns new
// strings, or of the function whose string returns are being prescanned (see
// fresh_string_prescan_fn), such as `object_id(key[1..])` in a branch of object_id. The
// prescan has not resolved the call, so only a plain name that is a function of the current
// module proves the callee. A method, a function of another module or a callback can have the
// same name and return a borrowed string.
fn (tc &TypeChecker) ownership_prescan_fresh_string_branch_call(node flat.Node) bool {
	if node.children_count == 0 { return false }
	callee := tc.a.child_node(&node, 0)
	if callee.kind != .ident { return false }
	name := tc.local_bare_fn_key(callee.value) or { return false }
	return_type := tc.fn_ret_types[name] or { return false }
	if unalias_type(return_type) !is String
		&& !(tc.ownership.option_strings_owned && tc.ownership_return_type_carries_string(return_type)) {
		return false
	}
	if name != tc.ownership.fresh_string_prescan_fn && !tc.ownership_fn_returns_fresh_string(name) {
		return false
	}
	return !tc.ownership_node_binds_name(tc.ownership.fresh_string_prescan_node, callee.value)
}

// ownership_node_binds_name reports whether `node` can declare a parameter or a local called
// `name`. Every use of the name other than as the callee of a call counts, so the result can
// be true for a function that is only passed as a value.
fn (tc &TypeChecker) ownership_node_binds_name(node flat.Node, name string) bool {
	if node.kind in [.param, .ident] && node.value == name { return true }
	for i in 0 .. node.children_count {
		child := tc.a.child_node(&node, i)
		if i == 0 && node.kind == .call && child.kind == .ident { continue }
		if tc.ownership_node_binds_name(*child, name) { return true }
	}
	return false
}

// ownership_unwrapped_fresh_string reports an unwrap of a call that returns fresh strings
// (`f()!`, or `f() or { ... }` whose block yields a literal or a fresh string). The value is
// new storage or a literal, so a caller that only reads it can free it.
pub fn (tc &TypeChecker) ownership_unwrapped_fresh_string(id flat.NodeId) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) { return false }
	node := tc.a.node(clean_id)
	if node.kind != .or_expr || node.children_count == 0 { return false }
	source_id := tc.ownership_unwrap_expr(tc.a.child(node, 0))
	if !tc.valid_node_id(source_id) || tc.a.node(source_id).kind != .call { return false }
	owns_options := tc.ownership != unsafe { nil } && tc.ownership.option_strings_owned
	if owns_options && tc.ownership.fresh_string_prescan_fn != '' {
		// The prescan has only the last name of an unresolved callee, which is not proof.
		if !tc.ownership_prescan_fresh_string_branch_call(tc.a.node(source_id)) { return false }
	} else if !tc.ownership_fn_returns_fresh_string(tc.ownership_call_name(source_id)) {
		return false
	}
	if node.value == '!' { return true }
	if node.children_count < 2 { return false }
	// An `or` block that returns gives the unwrapped value nothing.
	block := tc.a.node(tc.a.child(node, 1))
	if owns_options && block.kind == .block && block.children_count > 0
		&& tc.a.child_node(block, block.children_count - 1).kind == .return_stmt {
		return true
	}
	return tc.ownership_fresh_string_branch(tc.a.child(node, 1))
}

// ownership_sum_constructor_payload reads only constructor syntax and declaration
// metadata, so it is safe before lexical checker scopes are seeded.
fn (tc &TypeChecker) ownership_sum_constructor_payload(id flat.NodeId) ?flat.NodeId {
	current := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(current) { return none }
	node := tc.a.node(current)
	if node.kind == .cast_expr && node.children_count > 0 && node.source_value_id() != 0
		&& unalias_type(tc.parse_type(node.source_value_id())) is SumType {
		return tc.ownership_unwrap_expr(tc.a.child(node, 0))
	}
	if node.kind == .call && node.children_count == 2 {
		if _ := tc.sum_constructor_call_name(*node) {
			return tc.ownership_unwrap_expr(tc.call_arg_value(tc.a.child(node, 1)))
		}
	}
	return none
}

fn (tc &TypeChecker) ownership_sum_pointer_alias_payload(id flat.NodeId) flat.NodeId {
	mut current := tc.ownership_unwrap_expr(id)
	for tc.valid_node_id(current) {
		node := tc.a.node(current)
		if node.kind != .cast_expr || node.children_count == 0 || node.source_value_id() == 0
			|| unalias_type(tc.parse_type(node.source_value_id())) !is Pointer {
			break
		}
		current = tc.ownership_unwrap_expr(tc.a.child(node, 0))
	}
	return current
}

// Literal ownership needs no expression resolution. In particular, an expected
// Sum annotation must not turn a scalar-only value variant into an owner.
fn (tc &TypeChecker) ownership_sum_payload_is_fresh_literal(id flat.NodeId) bool {
	payload_id := tc.ownership_sum_pointer_alias_payload(id)
	if !tc.valid_node_id(payload_id) { return false }
	payload := tc.a.node(payload_id)
	if payload.kind == .prefix && payload.op == .amp && payload.children_count > 0 {
		value := tc.a.child_node(payload, 0)
		return value.kind in [.struct_init, .assoc, .array_literal, .array_init, .map_init]
	}
	if payload.kind in [.struct_init, .assoc] && payload.source_value_id() != 0 {
		return tc.ownership_type_requires_destruction(tc.parse_type(payload.source_value_id()))
	}
	return payload.kind in [.array_literal, .array_init, .map_init]
}

// A sum owns fresh payload storage without making borrowed pointer wrappers
// move-only. Existing named owners are transferred by the ordinary move paths.
fn (tc &TypeChecker) ownership_sum_value_creates_owner(id flat.NodeId, target_type Type) bool {
	if unalias_type(target_type) !is SumType || !tc.valid_node_id(id) { return false }
	payload_id := tc.ownership_sum_constructor_payload(id) or { tc.ownership_unwrap_expr(id) }
	if tc.ownership_sum_payload_is_fresh_literal(payload_id) { return true }
	if payload_id == id || tc.ownership_expr_ident_name(payload_id).len > 0 { return false }
	return tc.ownership_expr_creates_owned_value(payload_id)
}

// ownership_fn_value_returns_owned reports whether invoking a function value produces a
// fresh owner according to the ownership return analysis.
pub fn (tc &TypeChecker) ownership_fn_value_returns_owned(id flat.NodeId, enclosing_fn string, module_name string) bool {
	if tc.ownership == unsafe { nil } || !tc.valid_node_id(id) {
		return false
	}
	mut names := []string{}
	if resolved := tc.resolved_fn_value_name(id) {
		names << resolved
		names << ownership_qualify_name(module_name, resolved)
	}
	node := tc.a.nodes[int(id)]
	parent_fn := ownership_qualify_fn_decl_name(module_name, enclosing_fn)
	if node.kind == .fn_literal {
		names << ownership_fn_literal_name(parent_fn, id)
	} else if node.kind == .lambda_expr {
		names << ownership_lambda_name(parent_fn, id)
	} else if node.kind == .ident && node.value.len > 0 {
		names << node.value
		names << ownership_qualify_name(module_name, node.value)
	}
	for name in names {
		if name.len > 0 && name in tc.ownership.ownership_fns {
			return true
		}
	}
	return false
}

// ownership_call_result_source_args returns call arguments that the ownership return analysis
// found may flow into the call result, either directly or into one of its descendants.
pub fn (mut tc TypeChecker) ownership_call_result_source_args(id flat.NodeId) []flat.NodeId {
	if tc.ownership == unsafe { nil } {
		return []flat.NodeId{}
	}
	projection := tc.ownership_call_projection(id) or { return []flat.NodeId{} }
	call_id := projection.call_id
	if !tc.valid_node_id(call_id) {
		return []flat.NodeId{}
	}
	node := tc.a.nodes[int(call_id)]
	if node.kind != .call {
		return []flat.NodeId{}
	}
	info := tc.resolve_call_info(call_id, node) or { return []flat.NodeId{} }
	return tc.ownership_call_result_source_args_with_info(projection, node, info)
}

fn (mut tc TypeChecker) ownership_call_result_source_args_with_info(projection OwnershipCallProjection, node flat.Node, info CallInfo) []flat.NodeId {
	call_name := if info.name.len > 0 {
		info.name
	} else {
		tc.ownership_call_name(projection.call_id)
	}
	mut param_indices := []int{}
	mut direct_param_indices := map[int]bool{}
	for param_idx in tc.ownership_state().ownership_fn_returns_param[call_name] {
		direct_param_indices[param_idx] = true
		if param_idx !in param_indices {
			param_indices << param_idx
		}
	}
	for slot in tc.ownership_state().ownership_fn_return_params[call_name] {
		if projection.suffix.len > 0 && slot.slot_idx != 0 {
			continue
		}
		direct_param_indices[slot.param_idx] = true
		if slot.param_idx !in param_indices {
			param_indices << slot.param_idx
		}
	}
	for desc in tc.ownership_state().ownership_fn_return_param_descs[call_name] {
		if projection.suffix.len > 0 && (desc.slot_idx != 0
			|| (desc.target_suffix.len > 0
				&& !ownership_storage_keys_overlap(desc.target_suffix, projection.suffix))) {
			continue
		}
		if desc.param_idx !in param_indices {
			param_indices << desc.param_idx
		}
	}
	mut args := []flat.NodeId{cap: param_indices.len}
	for param_idx in param_indices {
		if arg_id := tc.ownership_call_arg_for_return_param_info(node, info, param_idx) {
			if projection.suffix.len > 0 && param_idx in direct_param_indices {
				if projected_id := tc.ownership_aggregate_projection_expr(arg_id, projection.suffix) {
					args << projected_id
					continue
				}
			}
			args << arg_id
		}
	}
	return args
}

// ownership_call_result_sources returns the argument-to-result projection mappings found by
// ownership return analysis.
pub fn (mut tc TypeChecker) ownership_call_result_sources(id flat.NodeId) []OwnershipCallResultSource {
	if tc.ownership == unsafe { nil } {
		return []OwnershipCallResultSource{}
	}
	projection := tc.ownership_call_projection(id) or { return []OwnershipCallResultSource{} }
	call_id := projection.call_id
	if !tc.valid_node_id(call_id) {
		return []OwnershipCallResultSource{}
	}
	node := tc.a.nodes[int(call_id)]
	if node.kind != .call {
		return []OwnershipCallResultSource{}
	}
	info := tc.resolve_call_info(call_id, node) or { return []OwnershipCallResultSource{} }
	call_name := if info.name.len > 0 { info.name } else { tc.ownership_call_name(call_id) }
	is_multi_return := tc.resolve_type(call_id) is MultiReturn
	mut result := []OwnershipCallResultSource{}
	for param_idx in tc.ownership_state().ownership_fn_returns_param[call_name] {
		if arg_id := tc.ownership_call_arg_for_return_param_info(node, info, param_idx) {
			if tc.ownership_call_returns_detached_array_header(call_name, param_idx, arg_id) {
				continue
			}
			candidate := OwnershipCallResultSource{
				arg_id: arg_id
			}
			if candidate !in result {
				result << candidate
			}
		}
	}
	for slot in tc.ownership_state().ownership_fn_return_params[call_name] {
		if arg_id := tc.ownership_call_arg_for_return_param_info(node, info, slot.param_idx) {
			if tc.ownership_call_returns_detached_array_header(call_name, slot.param_idx, arg_id) {
				continue
			}
			candidate := OwnershipCallResultSource{
				arg_id:        arg_id
				target_suffix: if is_multi_return { '[${slot.slot_idx}]' } else { '' }
			}
			if candidate !in result {
				result << candidate
			}
		}
	}
	for desc in tc.ownership_state().ownership_fn_return_param_descs[call_name] {
		source := tc.ownership_call_arg_for_return_param_source_info(node, info, desc.param_idx, desc.source_suffix) or { continue }
		slot_prefix := if is_multi_return { '[${desc.slot_idx}]' } else { '' }
		candidate := OwnershipCallResultSource{
			arg_id:           source.arg_id
			source_suffix:    source.source_suffix
			target_suffix:    slot_prefix + desc.target_suffix
			source_is_prefix: desc.source_is_prefix
		}
		if candidate !in result {
			result << candidate
		}
	}
	return result
}

// Compose an aggregate result projection with its argument-to-result aliases.
fn (mut tc TypeChecker) ownership_call_result_projection_sources(id flat.NodeId, suffix string) []OwnershipCallResultSource {
	mut result := []OwnershipCallResultSource{}
	for source in tc.ownership_call_result_sources(id) {
		if ownership_storage_suffix_contains(source.target_suffix, suffix) {
			result << OwnershipCallResultSource{
				arg_id:           source.arg_id
				source_suffix:    source.source_suffix + suffix[source.target_suffix.len..]
				source_is_prefix: source.source_is_prefix
			}
		} else if ownership_storage_suffix_contains(suffix, source.target_suffix) {
			result << OwnershipCallResultSource{
				arg_id:           source.arg_id
				source_suffix:    source.source_suffix
				target_suffix:    source.target_suffix[suffix.len..]
				source_is_prefix: source.source_is_prefix
			}
		}
	}
	return result
}

// A builtin filter always owns its new buffer and the cloned selected elements.
// A user method with the same name must keep its own return-ownership summary.
fn (tc &TypeChecker) ownership_array_filter_call_is_fresh(id flat.NodeId) bool {
	call_id := tc.ownership_unwrap_expr(id)
	recv_id := tc.ownership_filter_receiver_id(call_id)
	if !tc.valid_node_id(recv_id) {
		return false
	}
	if !tc.ownership_type_uses_builtin_filter(tc.resolve_type(recv_id)) {
		return false
	}
	if name := tc.resolved_call_name(call_id) {
		if name != '' {
			return is_array_filter_call_name(name)
		}
	}
	return true
}

fn (tc &TypeChecker) ownership_expr_is_owned_filter_call(id flat.NodeId) bool {
	return tc.autofree_mode && tc.ownership_array_filter_call_is_fresh(id)
}

// A builtin map owns its new buffer. Its lowering pushes fresh mapped values directly
// and clones every other value that needs destruction, so the elements are owned too.
// An element type without a usable clone keeps the result untracked.
fn (tc &TypeChecker) ownership_array_map_call_is_fresh(id flat.NodeId) bool {
	call_id := tc.ownership_unwrap_expr(id)
	recv_id := tc.ownership_array_method_receiver_id(call_id, 'map')
	if !tc.valid_node_id(recv_id) {
		return false
	}
	return tc.ownership_map_call_is_owned(call_id, tc.resolve_type(recv_id), tc.resolve_type(call_id))
}

fn (tc &TypeChecker) ownership_expr_is_owned_map_call(id flat.NodeId) bool {
	return tc.autofree_mode && tc.ownership_array_map_call_is_fresh(id)
}

fn (tc &TypeChecker) ownership_map_call_is_owned(call_id flat.NodeId, recv_type Type, result_type Type) bool {
	if !tc.ownership_type_uses_builtin_array_method(recv_type, 'map') {
		return false
	}
	if name := tc.resolved_call_name(call_id) {
		if name != '' && name != 'array.map' {
			return false
		}
	}
	clean := unalias_type(result_type)
	elem_type := match clean {
		Array { *clean.elem_type }
		ArrayFixed { *clean.elem_type }
		else { return false }
	}
	return tc.ownership_default_clone_missing_method(elem_type) == none
}

// The builtin split returns an independently allocated array of copied strings.
// Its loop-built return does not satisfy the array-literal freshness prescan.
fn (tc &TypeChecker) ownership_string_split_call_is_fresh(id flat.NodeId) bool {
	call_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(call_id) || tc.a.node(call_id).kind != .call {
		return false
	}
	name := tc.resolved_call_name(call_id) or { return false }
	return name in ['string.split', 'string.split_n', 'string.split_nth', 'string.split_into_lines',
		'string.fields']
		&& tc.ownership_fn_declared_in_builtin(name)
}

// Record the root owner, not only returned element descendants, for autofree.
fn (tc &TypeChecker) ownership_expr_is_owned_split_call(id flat.NodeId) bool {
	return tc.autofree_mode && tc.ownership_string_split_call_is_fresh(id)
}

fn (tc &TypeChecker) ownership_type_uses_builtin_filter(recv_type Type) bool {
	return tc.ownership_type_uses_builtin_array_method(recv_type, 'filter')
}

fn (tc &TypeChecker) ownership_type_uses_builtin_array_method(recv_type Type, method string) bool {
	clean := unalias_and_unwrap_pointer_type(recv_type)
	if clean !is Array && clean !is ArrayFixed {
		return false
	}
	for name in receiver_method_name_candidates(unwrap_pointer(recv_type), method, tc.cur_module) {
		if name in tc.fn_ret_types && tc.method_can_be_called_on_receiver(recv_type, method, name)
			&& !tc.ownership_fn_declared_in_builtin(name) {
			return false
		}
	}
	return true
}

fn (tc &TypeChecker) ownership_filter_receiver_id(id flat.NodeId) flat.NodeId {
	return tc.ownership_array_method_receiver_id(id, 'filter')
}

fn (tc &TypeChecker) ownership_array_method_receiver_id(id flat.NodeId, method string) flat.NodeId {
	call_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(call_id) {
		return flat.empty_node
	}
	node := tc.a.node(call_id)
	if node.kind != .call || node.children_count != 2 {
		return flat.empty_node
	}
	callee := tc.a.child_node(node, 0)
	if callee.kind != .selector || callee.value != method || callee.children_count == 0 {
		return flat.empty_node
	}
	return tc.a.child(callee, 0)
}

fn (tc &TypeChecker) ownership_clone_receiver_name(id flat.NodeId) string {
	recv_id := tc.ownership_clone_receiver_id(id)
	if !tc.valid_node_id(recv_id) {
		return ''
	}
	return tc.ownership_expr_ident_name(recv_id)
}

fn (tc &TypeChecker) ownership_clone_receiver_id(id flat.NodeId) flat.NodeId {
	call_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(call_id) {
		return flat.empty_node
	}
	node := tc.a.nodes[int(call_id)]
	if node.kind != .call || node.children_count == 0 {
		return flat.empty_node
	}
	fn_node := tc.a.child_node(&node, 0)
	if fn_node.kind != .selector || fn_node.value != 'clone' || fn_node.children_count == 0 {
		return flat.empty_node
	}
	return tc.a.child(fn_node, 0)
}

fn (tc &TypeChecker) ownership_expr_is_borrow(id flat.NodeId) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.nodes[int(clean_id)]
	return node.kind == .prefix && node.op == .amp
}

fn (tc &TypeChecker) ownership_borrowed_name(id flat.NodeId) string {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return ''
	}
	node := tc.a.nodes[int(clean_id)]
	if node.kind == .prefix && node.op == .amp && node.children_count > 0 {
		return tc.ownership_expr_ident_name(tc.a.child(&node, 0))
	}
	return ''
}

fn (tc &TypeChecker) ownership_expr_ident_name(id flat.NodeId) string {
	if !tc.valid_node_id(id) {
		return ''
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.ident {
			return node.value
		}
		.paren, .expr_stmt, .cast_expr {
			if node.children_count > 0 {
				return tc.ownership_expr_ident_name(tc.a.child(&node, 0))
			}
		}
		.selector {
			if node.children_count > 0 && node.value.len > 0 && valid_string_data(node.value) {
				base_id := tc.a.child(&node, 0)
				base_node := tc.a.nodes[int(base_id)]
				base := if base_node.kind == .ident {
					if _ := tc.cur_scope.lookup_id(base_node.name_id()) {
						tc.ownership_expr_ident_name(base_id)
					} else {
						tc.resolve_import_alias(base_node.value) or {
							tc.ownership_expr_ident_name(base_id)
						}
					}
				} else {
					tc.ownership_expr_ident_name(base_id)
				}
				if base.len > 0 {
					return '${base}.${node.value}'
				}
			}
		}
		.index {
			if node.children_count >= 2 {
				base := tc.ownership_expr_ident_name(tc.a.child(&node, 0))
				index := tc.ownership_index_key_part(tc.a.child(&node, 1))
				if base.len > 0 && index.len > 0 {
					return '${base}[${index}]'
				}
			}
		}
		else {}
	}

	return ''
}

// ownership_expr_moves_storage reports whether evaluating `source_id` moves storage that
// overlaps the assignment target.
pub fn (tc &TypeChecker) ownership_expr_moves_storage(source_id flat.NodeId, target_id flat.NodeId) bool {
	target := tc.ownership_expr_ident_name(target_id)
	if target.len == 0 {
		return false
	}
	return tc.ownership_expr_moves_named_storage(source_id, target)
}

// ownership_append_moved_source returns the source storage whose elements the
// append at `id` moved into its destination. Lowering empties that source so its
// cleanup cannot release the transferred elements a second time.
pub fn (tc &TypeChecker) ownership_append_moved_source(id flat.NodeId) ?string {
	if tc.ownership == unsafe { nil } {
		return none
	}
	source := tc.ownership.append_element_move_sources[int(id)] or { return none }
	return source
}

// ownership_rhs_borrows_indexed_storage reports whether the assignment RHS at `rhs_id`
// borrows any indexed storage. The destination need not be the same slot: assigning a borrow
// from `m[a]` to `m[b]` must still clone because `m[a]` remains an owner. It resolves local
// alias chains such as `arr -> val -> m[k]` through the active alias set.
fn (tc &TypeChecker) ownership_rhs_borrows_indexed_storage(rhs_id flat.NodeId) bool {
	if tc.ownership == unsafe { nil } {
		return false
	}
	rhs_name := tc.ownership_expr_ident_name(rhs_id)
	if rhs_name.len == 0 {
		return false
	}
	return ownership_alias_chain_borrows_indexed_storage(tc.ownership.pointer_index_aliases, rhs_name)
}

// ownership_rhs_may_borrow_storage reports whether a map assignment reads through an indexed
// alias. Lowering clones the RHS whether that source slot is the same as or distinct from the
// destination slot.
fn (tc &TypeChecker) ownership_rhs_may_borrow_storage(rhs_id flat.NodeId, lhs_id flat.NodeId) bool {
	return tc.ownership_lvalue_contains_map_index(lhs_id)
		&& tc.ownership_rhs_borrows_indexed_storage(rhs_id)
}

// ownership_expr_clones_borrowed_storage reports whether ownership analysis decided that
// this indexed-alias read must be cloned before its assignment target is overwritten.
pub fn (tc &TypeChecker) ownership_expr_clones_borrowed_storage(id flat.NodeId) bool {
	return int(id) >= 0 && tc.ownership != unsafe { nil }
		&& tc.ownership.borrowed_storage_clone_reads[int(id)]
}

// ownership_pointer_alias_target returns the indexed storage a pointer expression aliases.
// It follows both `&(index [as T])` expressions and identifier copies of a recorded alias.
// Such an address-of is how code takes a mutable reference into a map/array slot (for example
// `arr := &(m[k] as []T)`); the checker records it so a later store `m[k] = arr` is recognized
// and cloned (see
// ownership_rhs_borrows_indexed_storage).
fn (tc &TypeChecker) ownership_pointer_alias_target(id flat.NodeId) ?string {
	if !tc.valid_node_id(id) {
		return none
	}
	mut cur := id
	for tc.valid_node_id(cur) {
		n := tc.a.nodes[int(cur)]
		// An unsafe lookup still points into the original map slot.
		if n.kind == .block && n.value == 'unsafe' && n.children_count == 1 {
			cur = tc.a.child(&n, 0)
			continue
		}
		if n.kind in [.paren, .cast_expr, .expr_stmt] && n.children_count > 0 {
			cur = tc.a.child(&n, 0)
			continue
		}
		if n.kind == .call && n.children_count == 2 {
			if _ := tc.sum_constructor_call_name(n) {
				cur = tc.call_arg_value(tc.a.child(&n, 1))
				continue
			}
		}
		break
	}
	if !tc.valid_node_id(cur) {
		return none
	}
	node := tc.a.nodes[int(cur)]
	if node.kind == .ident && (unalias_type(tc.resolve_type(cur)) is Pointer || unalias_type(tc.resolve_type(cur)) is SumType) {
		name := tc.ownership_expr_ident_name(cur)
		if name.len > 0 {
			return tc.ownership.pointer_index_aliases[name] or { none }
		}
		return none
	}
	if node.kind != .prefix || node.op != .amp || node.children_count == 0 {
		return none
	}
	cur = tc.a.child(&node, 0)
	for tc.valid_node_id(cur) {
		n := tc.a.nodes[int(cur)]
		if n.kind in [.paren, .cast_expr, .expr_stmt, .as_expr] && n.children_count > 0 {
			cur = tc.a.child(&n, 0)
			continue
		}
		// `&(index as T)` points into that slot; `&(local as T)` points into a local that may
		// itself alias a slot (a guard binding such as `val := t[k]`), resolved transitively.
		if (n.kind == .index && n.value != 'range') || n.kind == .ident {
			name := tc.ownership_expr_ident_name(cur)
			return if name.len > 0 { name } else { none }
		}
		break
	}
	return none
}

fn (tc &TypeChecker) ownership_expr_moves_named_storage(source_id flat.NodeId, target string) bool {
	if !tc.valid_node_id(source_id) {
		return false
	}
	if tc.ownership_expr_is_owned_string_range(source_id) {
		return false
	}
	node := tc.a.nodes[int(source_id)]
	if node.kind in [.paren, .expr_stmt, .cast_expr] && node.children_count > 0 {
		return tc.ownership_expr_moves_named_storage(tc.a.child(&node, 0), target)
	}
	if node.kind == .prefix && node.op == .amp {
		return false
	}
	mut results := []flat.NodeId{}
	if tc.ownership_collect_branch_results(source_id, mut results) {
		return results.any(tc.ownership_branch_result_moves_named_storage(it, target))
	}
	source := tc.ownership_expr_ident_name(source_id)
	if source.len > 0 && ownership_storage_keys_overlap(source, target) {
		return true
	}
	if node.kind != .call || node.children_count == 0 {
		return false
	}
	fn_node := tc.a.child_node(&node, 0)
	call_name := tc.ownership_call_name(source_id)
	// Each return of the callee is a new string (such as a concatenation of a field of its
	// receiver), so the result has none of the storage of its arguments.
	if tc.ownership_fn_returns_fresh_string(call_name) {
		return false
	}
	params := tc.fn_param_types_for_name(call_name)
	has_receiver := tc.ownership_call_has_receiver(node, fn_node, params)
	if has_receiver && fn_node.kind == .selector && fn_node.children_count > 0 {
		receiver_id := tc.a.child(fn_node, 0)
		receiver_type := if params.len > 0 { params[0] } else { Type(void_) }
		if (receiver_type !is Pointer || tc.ownership_call_returns_param(call_name, 0))
			&& !tc.ownership_method_keeps_receiver(fn_node.value)
			&& !tc.ownership_array_builtin_keeps_receiver(receiver_id, fn_node.value)
			&& !tc.ownership_map_builtin_keeps_receiver(receiver_id, fn_node.value)
			&& !tc.ownership_string_builtin_keeps_receiver(receiver_id, fn_node.value)
			&& tc.ownership_expr_moves_named_storage(receiver_id, target) {
			return true
		}
	}
	for i in 1 .. node.children_count {
		arg_id := tc.call_arg_value(tc.a.child(&node, i))
		param_idx := if has_receiver { i } else { i - 1 }
		if param_idx >= 0 && param_idx < params.len && params[param_idx] is Pointer
			&& !tc.ownership_call_returns_param(call_name, param_idx) {
			continue
		}
		if tc.ownership_expr_moves_named_storage(arg_id, target) {
			return true
		}
	}
	return false
}

// ownership_collect_branch_results adds to `results` every expression whose value the
// compound expression `id` can yield, looking through nested ones. It returns false, and adds
// nothing, when `id` is not such an expression.
fn (tc &TypeChecker) ownership_collect_branch_results(id flat.NodeId, mut results []flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	mut tails := []flat.NodeId{}
	match node.kind {
		.if_expr, .match_stmt {
			for i in 1 .. node.children_count {
				tails << tc.branch_tail_expr_id(tc.a.child(&node, i))
			}
		}
		.or_expr {
			tails << tc.a.child(&node, 0)
			if node.children_count > 1 && node.value !in ['!', '?'] {
				body_id := tc.a.child(&node, 1)
				typ := tc.resolve_type(id)
				if typ is MultiReturn {
					// `or { a, b }` yields every value of the list.
					for group in tc.tuple_tail_value_groups(body_id, typ.types.len, false) or {
						[][]flat.NodeId{}
					} {
						tails << group
					}
				}
				tails << tc.branch_tail_expr_id(body_id)
			}
		}
		.block {
			tails << tc.branch_tail_expr_id(id)
		}
		.lock_expr {
			tails << tc.branch_tail_expr_id(tc.a.child(&node, node.children_count - 1))
		}
		.dump_expr {
			tails << tc.a.child(&node, 0)
		}
		else {
			return false
		}
	}

	for tail in tails {
		clean_id := tc.ownership_unwrap_expr(tail)
		if !tc.ownership_collect_branch_results(clean_id, mut results) {
			results << tail
		}
	}
	return true
}

// ownership_branch_result_moves_named_storage reports whether the branch value at `id` shares
// storage with `target`. A value that is cloned does not, and an indexed read is cloned or
// clears its slot. A call does only if it is known to return an argument that shares it: a
// branch that keeps the old value also keeps it on the paths that replace it.
fn (tc &TypeChecker) ownership_branch_result_moves_named_storage(id flat.NodeId, target string) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) || tc.ownership_expr_is_borrowed_projection(id) {
		return false
	}
	node := tc.a.nodes[int(clean_id)]
	if node.kind == .index {
		return false
	}
	if node.kind != .call || node.children_count == 0 {
		return tc.ownership_expr_moves_named_storage(clean_id, target)
	}
	fn_node := tc.a.child_node(&node, 0)
	call_name := tc.ownership_call_name(clean_id)
	has_receiver := tc.ownership_call_has_receiver(node, fn_node, tc.fn_param_types_for_name(call_name))
	for i in 0 .. node.children_count {
		param_idx := if has_receiver { i } else { i - 1 }
		if !tc.ownership_call_returns_param(call_name, param_idx) {
			continue
		}
		arg_id := if i == 0 {
			tc.a.child(fn_node, 0)
		} else {
			tc.call_arg_value(tc.a.child(&node, i))
		}
		if tc.ownership_expr_moves_named_storage(arg_id, target) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) ownership_call_returns_param(fn_name string, param_idx int) bool {
	if fn_name == '' || param_idx < 0 || tc.ownership == unsafe { nil } {
		return false
	}
	params := tc.ownership.ownership_fn_returns_param[fn_name] or { return false }
	return param_idx in params
}

fn (tc &TypeChecker) ownership_call_has_receiver(node flat.Node, fn_node flat.Node, params []Type) bool {
	if fn_node.kind != .selector || fn_node.children_count == 0 {
		return false
	}
	base_node := tc.a.child_node(&fn_node, 0)
	if base_node.kind == .ident && !tc.ident_resolves_to_value(base_node.value) {
		if base_node.value == 'C' || base_node.value == tc.cur_module {
			return false
		}
		if _ := tc.resolve_import_alias(base_node.value) {
			return false
		}
		qbase := tc.qualify_type_name(base_node.source_value_id())
		if qbase in tc.structs || qbase in tc.enum_names || tc.sum_types.contains(qbase)
			|| qbase in tc.interface_names || tc.type_aliases.contains(qbase) {
			return false
		}
	}
	return params.len == 0 || params.len >= int(node.children_count)
}

fn (tc &TypeChecker) ownership_index_key_part(id flat.NodeId) string {
	return tc.ownership_index_key_part_depth(id, 0)
}

fn (tc &TypeChecker) ownership_index_key_part_depth(id flat.NodeId, depth int) string {
	if depth > 16 || !tc.valid_node_id(id) {
		return ''
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.int_literal {
			return ownership_canonical_int_key(node.value)
		}
		.char_literal {
			return ownership_canonical_char_key(node.value)
		}
		.string_literal {
			// Escapes and raw strings can spell one value in several ways; only
			// escape-free text is compared by its source spelling.
			if node.value.len > 0 && valid_string_data(node.value) && !node.value.contains('\\') {
				return node.value
			}
		}
		.bool_literal, .enum_val {
			if node.value.len > 0 && valid_string_data(node.value) {
				return node.value
			}
		}
		.ident {
			// A compile-time constant has one value, so two distinct constant keys
			// must not collapse to the same wildcard element. A local or parameter
			// may shadow a constant name, so fold only names that are not in scope.
			if tc.ident_resolves_to_value(node.value) {
				return '*'
			}
			if key := tc.const_key_for_name(node.value) {
				if expr_id := tc.const_exprs[key] {
					if expr_id != id {
						part := tc.ownership_index_key_part_depth(expr_id, depth + 1)
						if part.len > 0 && part != '*' {
							return part
						}
					}
				}
			}
			return '*'
		}
		.paren, .expr_stmt, .cast_expr {
			if node.children_count > 0 {
				return tc.ownership_index_key_part_depth(tc.a.child(&node, 0), depth + 1)
			}
		}
		else {}
	}

	return '*'
}

// ownership_canonical_int_key returns the decimal value of an integer literal, so
// `1`, `0x1`, `0b1` and `0_1` name the same element; unparsable literals give `*`.
fn ownership_canonical_int_key(value string) string {
	clean := value.replace('_', '')
	if clean.len == 0 || !valid_string_data(clean) {
		return '*'
	}
	parsed := strconv.common_parse_uint(clean, util.v_literal_parse_base(clean), 64, true, true) or {
		return '*'
	}
	return parsed.str()
}

// ownership_canonical_char_key returns the code point of a plain character literal
// as a decimal string, so it matches the same integer key; escapes give `*`.
fn ownership_canonical_char_key(value string) string {
	if value.len == 0 || !valid_string_data(value) || value.contains('\\') {
		return '*'
	}
	runes := value.runes()
	if runes.len != 1 {
		return '*'
	}
	return u32(runes[0]).str()
}

fn (tc &TypeChecker) ownership_lhs_name(id flat.NodeId) string {
	if !tc.valid_node_id(id) {
		return ''
	}
	return tc.ownership_expr_ident_name(id)
}

fn (tc &TypeChecker) ownership_call_receiver_id(node flat.Node) ?flat.NodeId {
	if node.kind != .call || node.children_count == 0 {
		return none
	}
	fn_node := tc.a.child_node(&node, 0)
	if fn_node.kind != .selector || fn_node.children_count == 0 {
		return none
	}
	return tc.a.child(fn_node, 0)
}

fn (tc &TypeChecker) ownership_call_name(id flat.NodeId) string {
	call_id := tc.ownership_unwrap_expr(id)
	idx := int(call_id)
	if name := tc.resolved_call_name(call_id) {
		return name
	}
	if !tc.valid_node_id(call_id) {
		return ''
	}
	node := tc.a.nodes[idx]
	if node.kind != .call || node.children_count == 0 {
		return ''
	}
	fn_node := tc.a.child_node(&node, 0)
	match fn_node.kind {
		.ident {
			if tc.ownership != unsafe { nil } {
				if mapped := tc.ownership.ownership_fn_value_vars[fn_node.value] {
					return mapped
				}
			}
			return fn_node.value
		}
		.selector {
			return fn_node.value
		}
		else {}
	}

	return ''
}

fn (mut tc TypeChecker) ownership_mark_owned(name string, typ Type, pos flat.NodeId) {
	tc.ownership_mark_owned_name(name, typ.source_type_id(), pos)
}

fn (mut tc TypeChecker) ownership_mark_owned_name(name string, type_name_id u32, pos flat.NodeId) {
	if name == '' || name == '_' { return }
	// An autofree call borrows a mutable parameter's slot. Replacements become
	// the caller's value; the callee must not acquire a scope-exit drop for it.
	if tc.autofree_mode && tc.visible_mut_param_binding_owns_name(name) {
		return
	}
	// A `__global` or a `static` local outlives the function, which must not drop its value.
	if tc.autofree_mode && tc.ownership_autofree_name_outlives_fn(name) {
		return
	}
	mut st := tc.ownership_state()
	st.owned_vars[name] = pos
	st.owned_var_types.set_id(name, if type_name_id != 0 {
		type_name_id
	} else {
		flat.source_type_string
	})
	st.moved_vars.delete(name)
}

// ownership_autofree_name_outlives_fn reports whether the storage `name` (or its root, for a
// field or element path) belongs to a `__global` or a `static` local of the current function.
fn (mut tc TypeChecker) ownership_autofree_name_outlives_fn(name string) bool {
	root_end := name.index_any('.[')
	root := if root_end > 0 { name[..root_end] } else { name }
	st := tc.ownership_state()
	if st.autofree_static_locals.len > 0 && st.autofree_static_locals['${st.cur_fn}\x01${root}'] {
		return true
	}
	return tc.global_names.len > 0 && tc.ident_is_global_binding(root)
}

fn (mut tc TypeChecker) ownership_type_name_for_var(name string) u32 {
	return tc.ownership_state().owned_var_types.type_id(name) or { flat.source_type_string }
}

fn (mut tc TypeChecker) ownership_move_var(name string, target string, pos flat.NodeId, is_fn_call bool, fn_name string, suggest_clone bool) {
	_ := tc.ownership_move_var_result(name, target, pos, is_fn_call, fn_name, suggest_clone)
}

fn (mut tc TypeChecker) ownership_move_var_result(name string, target string, pos flat.NodeId, is_fn_call bool, fn_name string, suggest_clone bool) bool {
	if !tc.ownership_can_move_var(name, target, pos) {
		return false
	}
	tc.ownership_record_var_move(name, target, pos, is_fn_call, fn_name, suggest_clone)
	return true
}

fn (mut tc TypeChecker) ownership_can_move_var(name string, target string, pos flat.NodeId) bool {
	mut st := tc.ownership_state()
	// A body that keeps V's value semantics records no moves (see ownership_begin_fn). Some
	// paths, such as transfers into dynamic array storage, still reach this point from it.
	if st.library_body_depth > 0 {
		return false
	}
	if moved := tc.ownership_moved_conflict(name) {
		// Autofree retains V1's aliasing semantics. Aggregate lowering can first
		// transfer a value into a temporary field and then transfer the same source
		// expression into its final container slot. Move the cleanup owner forward
		// instead of diagnosing that second transfer as a strict ownership error.
		if tc.autofree_mode && moved.name == name {
			st.moved_vars.delete(name)
		} else {
			// Re-moving the exact same value to the same target at the same node is one logical
			// move recorded twice, not a use-after-move. This happens when a returned struct's
			// owned descendant (e.g. `args.positional[*]`) is both marked as a return descendant
			// and swept again as overlapping dynamic storage in the same `return`. Treat it as a
			// no-op instead of reporting a spurious `use of moved value`.
			if moved.name == name && moved.info.moved_to == target && moved.info.move_pos == pos {
				return false
			}
			tc.ownership_report_moved(moved.name, moved.info, pos)
			return false
		}
	}
	if conflict := tc.ownership_borrow_conflict(name, pos) {
		msg := if conflict.name == name {
			'cannot move `${name}` because it is borrowed by `${conflict.borrow.borrower}`'
		} else {
			'cannot move `${name}` because `${conflict.name}` is borrowed by `${conflict.borrow.borrower}`'
		}
		tc.record_error(.assignment_mismatch, msg, pos)
		return false
	}
	return true
}

// ownership_return_clones_stored_local marks `return name` as a copy under -autofree when
// the local `name` has already moved into a field or an element. Both that storage and the
// caller would free the value otherwise.
fn (mut tc TypeChecker) ownership_return_clones_stored_local(name string, expr_id flat.NodeId) bool {
	if !tc.autofree_mode || tc.ownership_cur_fn_is_manualfree() || name == ''
		|| name.contains_any('.[') {
		return false
	}
	mut st := tc.ownership_state()
	if name in st.owned_vars {
		return false
	}
	moved := st.moved_vars[name] or { return false }
	if moved.is_fn_call || !moved.moved_to.contains_any('.[') {
		return false
	}
	id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(id) || tc.a.nodes[int(id)].kind != .ident {
		return false
	}
	typ := tc.resolve_type(id)
	if !tc.ownership_type_requires_destruction(typ) {
		return false
	}
	mut seen := map[u32]bool{}
	if tc.ownership_owned_storage_contains_pointer_sum(typ, 0, mut seen) {
		return false
	}
	if _ := tc.ownership_borrowed_copy_missing_clone(id, typ) {
		return false
	}
	st.borrowed_projection_actions[int(expr_id)] = .clone_value
	st.borrowed_projection_actions[int(id)] = .clone_value
	return true
}

fn (mut tc TypeChecker) ownership_record_var_move(name string, target string, pos flat.NodeId, is_fn_call bool, fn_name string, suggest_clone bool) {
	mut st := tc.ownership_state()
	tname := st.owned_var_types.type_id(name) or { flat.source_type_string }
	tc.ownership_mark_index_move_read(name, pos)
	st.owned_vars.delete(name)
	st.owned_var_types.delete(name)
	st.moved_vars[name] = MovedVar{
		moved_to:      target
		move_pos:      pos
		is_fn_call:    is_fn_call
		fn_name:       if fn_name != '' { fn_name } else { target }
		type_name:     tname
		suggest_clone: suggest_clone
	}
}

fn (mut tc TypeChecker) ownership_moved_conflict(name string) ?OwnershipMovedConflict {
	st := tc.ownership_state()
	if info := st.moved_vars[name] {
		return OwnershipMovedConflict{
			name: name
			info: info
		}
	}
	for moved_name, info in st.moved_vars {
		if moved_name == name {
			continue
		}
		if ownership_storage_keys_overlap(name, moved_name) {
			return OwnershipMovedConflict{
				name: moved_name
				info: info
			}
		}
	}
	return none
}

fn (mut tc TypeChecker) ownership_move_overlapping_dynamic_storage(source_name string, target string, pos flat.NodeId, is_fn_call bool, fn_name string, suggest_clone bool) []u32 {
	mut moved_types := []u32{}
	for owned_name in tc.ownership_owned_dynamic_overlap_names(source_name) {
		type_name := tc.ownership_type_name_for_var(owned_name)
		if tc.ownership_move_var_result(owned_name, target, pos, is_fn_call, fn_name, suggest_clone) {
			moved_types << type_name
		}
	}
	if moved_types.len > 0 {
		tc.ownership_mark_index_move_read(source_name, pos)
	}
	return moved_types
}

fn (mut tc TypeChecker) ownership_mark_index_move_read(name string, pos flat.NodeId) {
	if name == '' || !tc.valid_node_id(pos) {
		return
	}
	tc.ownership_mark_sum_move_read_in(pos, name)
	if !name.contains('[') { return }
	tc.ownership_mark_index_move_read_in(pos, name)
}

// ownership_struct_has_direct_handle_field reports whether a struct has a field that may
// name a resource (an integer, a pointer or a function), such as a file descriptor. A type
// with its own free() and such a field moves out of its container instead, so only one of
// them frees the resource.
fn (tc &TypeChecker) ownership_struct_has_direct_handle_field(name_id u32) bool {
	for field in tc.struct_fields_for_type(name_id) {
		clean := unalias_type(field.typ)
		match clean {
			Pointer, ISize, USize, FnType {
				return true
			}
			Primitive {
				if clean.props.has(.integer) {
					return true
				}
			}
			else {}
		}
	}
	return false
}

// ownership_type_drop_without_clone finds a non-handle struct that needs a custom clone.
fn (tc &TypeChecker) ownership_type_drop_without_clone(typ Type, mut seen map[u32]bool) ?string {
	match typ {
		Alias, OptionType, ResultType {
			return tc.ownership_type_drop_without_clone(typ.base_type, mut seen)
		}
		Array, ArrayFixed {
			return tc.ownership_type_drop_without_clone(typ.elem_type, mut seen)
		}
		Map {
			if bad := tc.ownership_type_drop_without_clone(typ.key_type, mut seen) {
				return bad
			}
			return tc.ownership_type_drop_without_clone(typ.value_type, mut seen)
		}
		Struct {
			name_id := typ.source_type_id()
			if seen[name_id] || tc.ownership_type_has_clone_method(typ) {
				return none
			}
			seen[name_id] = true
			if tc.ownership_type_has_explicit_drop(name_id) {
				if tc.ownership_struct_has_direct_handle_field(name_id) {
					return none
				}
				return typ.name()
			}
			for field in tc.struct_fields_for_type(name_id) {
				if !tc.ownership_type_requires_destruction(field.typ) {
					continue
				}
				if bad := tc.ownership_type_drop_without_clone(field.typ, mut seen) {
					return bad
				}
			}
			return none
		}
		else {
			return none
		}
	}
}

fn (mut tc TypeChecker) ownership_mark_sum_move_read_in(id flat.NodeId, name string) {
	if !tc.valid_node_id(id) { return }
	node := tc.a.node(id)
	if node.kind == .selector && tc.ownership_expr_ident_name(id) == name
		&& tc.sum_escape_has_pointer_variant(tc.resolve_type(id)) {
		tc.ownership_state().sum_move_reads[int(id)] = true
		return
	}
	for i in 0 .. node.children_count {
		tc.ownership_mark_sum_move_read_in(tc.a.child(node, i), name)
	}
}

// ownership_sum_read_moves_value reports a consumed pointer-Sum field read.
// Lowering clears its runtime owner flag after materializing the moved value.
pub fn (tc &TypeChecker) ownership_sum_read_moves_value(id flat.NodeId) bool {
	return tc.ownership != unsafe { nil } && tc.ownership.sum_move_reads[int(id)]
}

fn (mut tc TypeChecker) ownership_mark_index_move_read_in(id flat.NodeId, name string) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .index && node.value != 'range' && tc.ownership_expr_ident_name(id) == name
		&& tc.ownership_type_requires_destruction(tc.resolve_type(id)) {
		if tc.autofree_mode && tc.ownership_autofree_clone_index_read(id) {
			return
		}
		tc.ownership_state().index_move_reads[int(id)] = true
		if tc.autofree_mode {
			mut seen := map[u32]bool{}
			elem_type := tc.resolve_type(id)
			if type_name := tc.ownership_type_drop_without_clone(elem_type, mut seen) {
				container := name.all_before('[')
				tc.record_error(.assignment_mismatch, 'cannot read a `${elem_type.name()}` out of `${container}` with -autofree: `${type_name}` has a `free()` method but no `clone()` method, so the read would empty the element in `${container}`; implement `clone()` for `${type_name}`', id)
			}
		}
		return
	}
	for i in 0 .. node.children_count {
		tc.ownership_mark_index_move_read_in(tc.a.child(&node, i), name)
	}
}

// ownership_autofree_clone_index_read gives the reader of a container element a clone
// under -autofree, instead of moving the element out and clearing its slot. Autofree
// keeps V1's aliasing semantics (see ownership_report_moved): the container is still
// used after the read, so it must keep its element. A pointer sum, or a type with its
// own `free()` but no `clone()`, keeps moving: a structural copy would release the same
// resource twice (see ownership_type_drop_without_clone for the diagnostic). A
// `@[manualfree]` body gets no implicit cleanup, so its reads keep their move semantics.
fn (mut tc TypeChecker) ownership_autofree_clone_index_read(id flat.NodeId) bool {
	if tc.ownership_autofree_index_read_moves(tc.resolve_type(id)) {
		return false
	}
	if _ := tc.ownership_borrowed_copy_missing_clone(id, tc.resolve_type(id)) {
		return false
	}
	tc.ownership_state().borrowed_projection_actions[int(id)] = .clone_value
	return true
}

// ownership_autofree_index_read_moves reports whether an autofree read of a container
// element of type `typ` moves the element out of its slot instead of cloning it: in a
// `@[manualfree]` body, for a pointer sum, and for a type with its own `free()` but no
// `clone()`, where a structural copy would release the same resource twice.
fn (tc &TypeChecker) ownership_autofree_index_read_moves(typ Type) bool {
	if tc.ownership_cur_fn_is_manualfree() {
		return true
	}
	mut seen := map[u32]bool{}
	if tc.ownership_owned_storage_contains_pointer_sum(typ, 0, mut seen) {
		return true
	}
	mut resources := map[u64]bool{}
	if _ := tc.ownership_default_clone_missing_method_inner(typ, true, mut resources) {
		return true
	}
	return false
}

// ownership_autofree_clone_elem_copy marks the container element read `id` (whose
// storage name is `name`) to be cloned under -autofree when it is copied into a struct
// literal, so the element stays in its container. It reports false for values that keep
// moving (see ownership_autofree_clone_index_read).
fn (mut tc TypeChecker) ownership_autofree_clone_elem_copy(id flat.NodeId, name string) bool {
	if !tc.autofree_mode || !name.contains('[') || !tc.valid_node_id(id)
		|| !tc.ownership_type_requires_destruction(tc.resolve_type(id)) {
		return false
	}
	return tc.ownership_autofree_clone_index_read(id)
}

// ownership_mark_autofree_elem_storage handles storage `target_name` (a struct field)
// set from the container element read `id` under -autofree. Autofree keeps V1's aliasing
// semantics (see ownership_report_moved): the element stays in its container and the
// struct, which is destroyed as a whole, gets its own clone. An element that can't be
// cloned (see ownership_autofree_clone_index_read) moves out of its container instead,
// so only the struct frees it.
fn (mut tc TypeChecker) ownership_mark_autofree_elem_storage(target_name string, expr_id flat.NodeId, id flat.NodeId, pos flat.NodeId) bool {
	if !tc.autofree_mode || !tc.valid_node_id(id) || tc.a.node(id).kind != .index
		|| tc.ownership_cur_fn_is_manualfree() {
		return false
	}
	// A string range (`s[a..b]`) is a new string from `substr`, not an element that stays
	// in its container, so the struct owns it without a clone.
	if tc.ownership_expr_is_owned_string_range(id) { return false }
	name := tc.ownership_expr_ident_name(id)
	if tc.ownership_autofree_clone_elem_copy(id, name) {
		tc.ownership_state().borrowed_projection_actions[int(expr_id)] = .clone_value
		tc.ownership_mark_owned(target_name, tc.resolve_type(id), pos)
		return true
	}
	typ := tc.resolve_type(id)
	if !name.contains('[') || !tc.ownership_type_requires_destruction(typ) {
		return false
	}
	// A type that `x := values[i]` rejects (see ownership_type_drop_without_clone) is
	// left to the existing field-copy rules.
	mut seen := map[u32]bool{}
	if _ := tc.ownership_type_drop_without_clone(typ, mut seen) {
		return false
	}
	tc.ownership_mark_index_move_read_in(id, name)
	if tc.ownership_index_read_moves_value(id) {
		tc.ownership_mark_owned(target_name, typ, pos)
		return true
	}
	return false
}

// ownership_note_moved_assoc_base records that the struct update with base `base_id`
// moved the local `name` into its result. A local that lives outside an enclosing
// loop is read again by later iterations, so its replaced fields are kept.
fn (mut tc TypeChecker) ownership_note_moved_assoc_base(name string, base_id flat.NodeId, replaced map[string]bool) {
	mut st := tc.ownership_state()
	for group in st.branch_groups {
		if group.is_loop && name in group.base.owned_vars {
			return
		}
	}
	// Autofree permits reads through earlier shallow aliases. Even a chain
	// of moves has a final transfer into this base. Keep its fields alive
	// when the old name can still refer to their storage.
	if tc.autofree_mode {
		for _, move in st.moved_vars {
			if !move.is_fn_call && ownership_storage_keys_overlap(move.moved_to, name) {
				return
			}
		}
	}
	st.assoc_move_reads[int(base_id)] = .immediate
	if tc.autofree_mode {
		// A projection saved before the update can still refer to replaced
		// storage even if there are no further reads through the base name.
		escapes := tc.ownership_target_escaped_paths(OwnershipDropTarget{ local_aggregate: true }, name, flat.NodeId(-1))
		for path in escapes {
			if path in ['', '&'] || path.trim_left('&.').all_before('.').all_before('[').trim_right('!') in replaced {
				st.assoc_move_reads[int(base_id)] = .delayed
				break
			}
		}
	}
	// Every update that may have run is kept, for example one in each branch of an `if`.
	st.moved_assoc_base_owners[ownership_assoc_base_owner_key(st.cur_fn, name)] << OwnershipAssocBaseMove{
		replaced: replaced
		name:     name
		base_id:  base_id
	}
}

fn ownership_assoc_base_owner_key(fn_name string, name string) string {
	return '${fn_name}\x01${name.all_before('.').all_before('[')}'
}

fn ownership_clone_assoc_base_moves(src map[string][]OwnershipAssocBaseMove) map[string][]OwnershipAssocBaseMove {
	mut cloned := map[string][]OwnershipAssocBaseMove{}
	for key, moves in src {
		cloned[key] = moves.clone()
	}
	return cloned
}

// ownership_keep_read_assoc_base_fields keeps the replaced fields of struct update
// bases that are read after the update moved them. Autofree still allows such reads.
// The read does not consult the moved state, which branch merges may have restored.
fn (mut tc TypeChecker) ownership_keep_read_assoc_base_fields(id flat.NodeId) {
	mut st := tc.ownership_state()
	if st.moved_assoc_base_owners.len == 0 {
		return
	}
	name := tc.ownership_expr_ident_name(id)
	if name.len == 0 {
		return
	}
	moves := st.moved_assoc_base_owners[ownership_assoc_base_owner_key(st.cur_fn, name)] or {
		return
	}
	for move in moves {
		if move.base_id == id || tc.ownership_move_site_contains(move.base_id, id)
			|| !ownership_storage_keys_overlap(name, move.name) {
			continue
		}
		// A selector or a local copy can postpone a release until exit.
		// Other whole-value uses may transfer the old storage again.
		kind := tc.direct_parent_kind(id)
		idx := int(move.base_id)
		if name == move.name && kind != .selector && !(kind == .assoc && name in st.owned_vars) {
			if kind == .decl_assign && st.assoc_move_reads[idx] != .keep {
				st.assoc_move_reads[idx] = .local_alias
			} else {
				st.assoc_move_reads[idx] = .keep
			}
		} else if st.assoc_move_reads[idx] == .immediate {
			st.assoc_move_reads[idx] = .delayed
		}
	}
}

// ownership_assoc_base_moves_value reports whether a struct update consumes its whole base.
// Inherited fields move into the result; lowering must release fields that are replaced.
pub fn (tc &TypeChecker) ownership_assoc_base_moves_value(id flat.NodeId) bool {
	return int(id) >= 0 && tc.ownership != unsafe { nil }
		&& tc.ownership.assoc_move_reads[int(id)] == .immediate
}

// ownership_index_read_moves_value reports whether ownership analysis consumed the
// indexed storage at `id`. The transformer uses this to clear the source slot after
// materializing the moved value.
pub fn (tc &TypeChecker) ownership_index_read_moves_value(id flat.NodeId) bool {
	if int(id) < 0 || tc.ownership == unsafe { nil } {
		return false
	}
	if tc.ownership.index_move_reads[int(id)] {
		return true
	}
	return !isnil(tc.type_cache) && !isnil(tc.type_cache.generated_ownership_copies)
		&& tc.type_cache.generated_ownership_copies.index_move_reads[int(id)]
}

// ownership_sum_drop_consumes_storage reports whether a verified builtin drop call
// consumed the complete named sum owner at `id`, rather than a smartcast payload copy.
pub fn (tc &TypeChecker) ownership_sum_drop_consumes_storage(id flat.NodeId) bool {
	return int(id) >= 0 && tc.ownership != unsafe { nil }
		&& tc.ownership.owned_sum_drop_reads[int(id)]
}

// ownership_receiver_alias_arg_is_cloned reports whether ownership analysis retained a
// by-value argument because lowering clones it away from the pointer receiver it projects from.
pub fn (tc &TypeChecker) ownership_receiver_alias_arg_is_cloned(id flat.NodeId) bool {
	return int(id) >= 0 && tc.ownership != unsafe { nil }
		&& tc.ownership.receiver_alias_clone_reads[int(id)]
}

// ownership_expr_is_borrowed_projection reports whether ownership checking selected an
// independent clone for `id`. The transformer consumes this recorded decision instead of
// re-resolving lexical names after checking has finished.
pub fn (tc &TypeChecker) ownership_expr_is_borrowed_projection(id flat.NodeId) bool {
	if tc.ownership == unsafe { nil } || !tc.valid_node_id(id) {
		return false
	}
	if action := tc.ownership.borrowed_projection_actions[int(id)] {
		return action == .clone_value
	}
	if tc.ownership_generated_projection_is_borrowed(id) {
		return true
	}
	clean_id := tc.ownership_unwrap_expr(id)
	if clean_id == id || !tc.valid_node_id(clean_id) {
		return false
	}
	if action := tc.ownership.borrowed_projection_actions[int(clean_id)] {
		return action == .clone_value
	}
	return tc.ownership_generated_projection_is_borrowed(clean_id)
}

fn (tc &TypeChecker) ownership_generated_projection_is_borrowed(id flat.NodeId) bool {
	return !isnil(tc.type_cache) && !isnil(tc.type_cache.generated_ownership_copies)
		&& tc.type_cache.generated_ownership_copies.borrowed_projection_reads[int(id)]
}

// note_generated_ownership_copy preserves checked ownership decisions when transform
// copies an expression: a borrowed projection that was cloned, and an indexed value
// that was moved out of its container. The overlay belongs to this worker, not the
// shared ownership state.
pub fn (tc &TypeChecker) note_generated_ownership_copy(source flat.NodeId, generated flat.NodeId) {
	if isnil(tc.type_cache) {
		return
	}
	moves_index_value := tc.ownership_index_read_moves_value(source)
	clones_projection := tc.ownership_expr_is_borrowed_projection(source)
		|| tc.generated_projection_index_needs_clone(generated)
	if !moves_index_value && !clones_projection {
		return
	}
	mut cache := tc.type_cache
	if isnil(cache.generated_ownership_copies) {
		cache.generated_ownership_copies = &GeneratedOwnershipCopies{}
	}
	if clones_projection {
		cache.generated_ownership_copies.borrowed_projection_reads[int(generated)] = true
	}
	if moves_index_value {
		cache.generated_ownership_copies.index_move_reads[int(generated)] = true
	}
	if tc.generated_read_shares_literals(source) {
		cache.generated_ownership_copies.literal_sharing_reads[int(generated)] = true
	}
}

// note_generated_borrowed_read makes transform copy the borrowed value that `generated`, a
// node of a generic instance, reads (see note_generated_ownership_copy). The copy shares string
// literals: the instance can read a stored string without copying it and then free the slot,
// which is safe for a literal but not for a copy of it.
pub fn (tc &TypeChecker) note_generated_borrowed_read(generated flat.NodeId) {
	if isnil(tc.type_cache) {
		return
	}
	mut cache := tc.type_cache
	if isnil(cache.generated_ownership_copies) {
		cache.generated_ownership_copies = &GeneratedOwnershipCopies{}
	}
	cache.generated_ownership_copies.borrowed_projection_reads[int(generated)] = true
	cache.generated_ownership_copies.literal_sharing_reads[int(generated)] = true
}

// generated_read_shares_literals reports whether the copy of the value that `id` reads may share
// string literals (see note_generated_borrowed_read and literal_sharing_args).
pub fn (tc &TypeChecker) generated_read_shares_literals(id flat.NodeId) bool {
	if tc.ownership != unsafe { nil } && tc.ownership.literal_sharing_args.len > 0
		&& (tc.ownership.literal_sharing_args[int(id)]
			|| tc.ownership.literal_sharing_args[int(tc.ownership_unwrap_expr(id))]) {
		return true
	}
	if isnil(tc.type_cache) || isnil(tc.type_cache.generated_ownership_copies) {
		return false
	}
	copies := tc.type_cache.generated_ownership_copies
	return copies.literal_sharing_reads.len > 0 && (copies.literal_sharing_reads[int(id)]
		|| copies.literal_sharing_reads[int(tc.ownership_unwrap_expr(id))])
}

// note_generated_result_copy makes the read `id`, which a generic instance returns as its `!T`,
// a copy of the storage that its argument still owns.
pub fn (tc &TypeChecker) note_generated_result_copy(id flat.NodeId) {
	if !tc.autofree_mode || isnil(tc.ownership) || isnil(tc.type_cache) || !tc.valid_node_id(id) {
		return
	}
	typ := tc.resolve_type(id)
	if !tc.ownership_type_requires_destruction(typ) {
		return
	}
	mut seen := map[u32]bool{}
	if tc.ownership_type_has_drop_without_clone(typ, mut seen) {
		return
	}
	if _ := tc.ownership_borrowed_copy_missing_clone(id, typ) {
		return
	}
	mut cache := tc.type_cache
	if isnil(cache.generated_ownership_copies) {
		cache.generated_ownership_copies = &GeneratedOwnershipCopies{}
	}
	cache.generated_ownership_copies.borrowed_projection_reads[int(id)] = true
}

// generated_projection_index_needs_clone covers generic template clones whose map or
// array index read lost its checked borrowed-projection action when node types were
// substituted. Such a read must acquire independent container storage under autofree.
fn (tc &TypeChecker) generated_projection_index_needs_clone(generated flat.NodeId) bool {
	if !tc.autofree_mode || !tc.valid_node_id(generated) {
		return false
	}
	node := tc.a.node(generated)
	if node.kind != .index || node.value == 'range' || node.children_count == 0 {
		return false
	}
	if unalias_type(tc.resolve_type(generated)) !is Array {
		return false
	}
	base_type := unalias_type(tc.resolve_type(tc.a.child(node, 0)))
	return base_type is Map || base_type is Array || base_type is ArrayFixed
}

// ownership_borrowed_projection_action records how a read from retained storage is handled.
// Allocating string ranges retain ownership; local string views remain non-owning. Other
// cloneable values are marked for lowering; uncloneable values never fall through to moves.
fn (mut tc TypeChecker) ownership_borrowed_projection_action(id flat.NodeId, pos flat.NodeId) OwnershipBorrowedProjectionAction {
	return tc.ownership_projection_action(id, pos, false)
}

fn (mut tc TypeChecker) ownership_projection_action(id flat.NodeId, pos flat.NodeId, retained bool) OwnershipBorrowedProjectionAction {
	clean_id := tc.ownership_unwrap_expr(id)
	mut st := tc.ownership_state()
	if action := st.borrowed_projection_actions[int(id)] {
		return action
	}
	if clean_id != id {
		if action := st.borrowed_projection_actions[int(clean_id)] {
			st.borrowed_projection_actions[int(id)] = action
			return action
		}
	}
	if tc.ownership_expr_is_owned_string_range(clean_id) {
		st.borrowed_projection_actions[int(id)] = .owned_value
		st.borrowed_projection_actions[int(clean_id)] = .owned_value
		return .owned_value
	}
	if source_id := tc.ownership_interface_cast_source(clean_id) {
		// Interface boxing clones a borrowed concrete source before boxing it, so the
		// clone-or-reject decision belongs to the source type, not the interface.
		action := tc.ownership_projection_action(source_id, pos, retained)
		return if action == .clone_value { .not_borrowed } else { action }
	}
	if bad_type := tc.ownership_smartcast_view_missing_clone(clean_id) {
		// A smartcast of a view binding reads the shared box through a pointer, so
		// any copy of it would alias the box its container still drops.
		declared := tc.declared_smartcast_receiver_type(clean_id) or { tc.resolve_type(clean_id) }
		tc.record_error(.assignment_mismatch, 'cannot copy borrowed `${declared.name()}` value: `${bad_type}` requires ownership destruction but has no compatible `clone()` method; implement `IClone` or use a pointer', pos)
		st.borrowed_projection_actions[int(id)] = .reject_copy
		if clean_id != id {
			st.borrowed_projection_actions[int(clean_id)] = .reject_copy
		}
		return .reject_copy
	}
	if view_type := tc.ownership_smartcast_view_copy_type(clean_id) {
		// A local copied from a smartcast view (`w := v` inside `if v is T`) keeps
		// pointing into the shared box even when its own type is a pointer.
		if bad_type := tc.ownership_default_clone_missing_method(view_type) {
			tc.record_error(.assignment_mismatch, 'cannot copy borrowed `${view_type.name()}` value: `${bad_type}` requires ownership destruction but has no compatible `clone()` method; implement `IClone` or use a pointer', pos)
			st.borrowed_projection_actions[int(id)] = .reject_copy
			if clean_id != id {
				st.borrowed_projection_actions[int(clean_id)] = .reject_copy
			}
			return .reject_copy
		}
	}
	is_string_view := tc.ownership_expr_is_string_view(id)
	if !retained && !is_string_view && !tc.ownership_expr_borrows_storage(id) {
		return .not_borrowed
	}
	typ := tc.ownership_projection_value_type(clean_id)
	mut action := OwnershipBorrowedProjectionAction.clone_value
	if is_string_view {
		action = .string_view
	} else if tc.ownership_shares_own_clone_receiver(clean_id, typ) {
		action = .not_borrowed
	} else if bad_type := tc.ownership_borrowed_copy_missing_clone(clean_id, typ) {
		tc.record_error(.assignment_mismatch, 'cannot copy borrowed `${typ.name()}` value: `${bad_type}` requires ownership destruction but has no compatible `clone()` method; implement `IClone` or use a pointer', pos)
		action = .reject_copy
	}
	st.borrowed_projection_actions[int(id)] = action
	if clean_id != id {
		st.borrowed_projection_actions[int(clean_id)] = action
	}
	return action
}

// ownership_smartcast_view_missing_clone reports the type that cannot be cloned when `id`
// smartcasts a loop view or `mut` guard view binding. The binding shares its declared
// value with the container, and a smartcast copy of it keeps sharing that heap box, so
// the declared type decides whether the copy can become independent.
fn (tc &TypeChecker) ownership_smartcast_view_missing_clone(id flat.NodeId) ?string {
	if !tc.ownership_expr_is_smartcast_variant_ident(id) {
		return none
	}
	name := tc.a.node(id).value
	if !tc.ownership_name_is_loop_view_binding(name)
		&& !tc.ownership_name_is_mut_guard_view_binding(name) {
		return none
	}
	declared := tc.declared_smartcast_receiver_type(id) or { return none }
	return tc.ownership_default_clone_missing_method(declared)
}

// ownership_inherit_smartcast_view makes `lhs_name` a view of the same container slot
// when `rhs_id` is an uncloneable smartcast of a loop view or `mut` guard view binding,
// directly (`w := v`) or re-boxed (`w := Value(v)`). The local keeps sharing the box the
// container drops, so it inherits the binding's loans and any copy of it is rejected.
fn (mut tc TypeChecker) ownership_inherit_smartcast_view(lhs_name string, rhs_id flat.NodeId) bool {
	mut source_id := tc.ownership_unwrap_expr(rhs_id)
	if cast_source := tc.ownership_interface_cast_source(source_id) {
		source_id = tc.ownership_unwrap_expr(cast_source)
	}
	if tc.ownership_smartcast_view_missing_clone(source_id) == none {
		return false
	}
	view := tc.a.node(source_id).value
	if view == lhs_name {
		return false
	}
	mut st := tc.ownership_state()
	mut inherited := map[string][]BorrowInfo{}
	for var_name, borrows in st.borrowed_vars {
		for borrow in borrows {
			if borrow.borrower == view {
				inherited[var_name] << BorrowInfo{
					borrower: lhs_name
					pos:      borrow.pos
					is_mut:   borrow.is_mut
				}
			}
		}
	}
	if inherited.len == 0 {
		return false
	}
	st.owned_vars.delete(lhs_name)
	st.owned_var_types.delete(lhs_name)
	for var_name, borrows in inherited {
		mut updated := st.borrowed_vars[var_name] or { []BorrowInfo{} }.clone()
		updated << borrows
		st.borrowed_vars[var_name] = updated
	}
	return true
}

// ownership_smartcast_view_copy_type returns the declared type of the view binding that
// the local `id` copied a smartcast of. Such a local carries the binding's loan, recorded
// at the binding's own declaration (see ownership_inherit_smartcast_view).
fn (tc &TypeChecker) ownership_smartcast_view_copy_type(id flat.NodeId) ?Type {
	if !tc.valid_node_id(id) || tc.a.node(id).kind != .ident || tc.ownership == unsafe { nil } {
		return none
	}
	name := tc.a.node(id).value
	for _, borrows in tc.ownership.borrowed_vars {
		for borrow in borrows {
			if borrow.borrower != name || !tc.valid_node_id(borrow.pos) {
				continue
			}
			mut binding_id := borrow.pos
			mut declared_id := borrow.pos
			if borrow.is_mut {
				// The guard binding itself resolves to its smartcast type, so the
				// declared type comes from the guarded option.
				guard := tc.a.node(borrow.pos)
				if guard.kind != .decl_assign || guard.children_count < 2 {
					continue
				}
				binding_id = tc.a.child(guard, 0)
				declared_id = tc.a.child(guard, 1)
			} else if tc.a.node(tc.direct_parent_id(borrow.pos)).kind != .for_in_stmt {
				continue
			}
			binding := tc.a.node(binding_id)
			if binding.kind == .ident && binding.value != name {
				return unwrap_option_or_result(tc.resolve_type(declared_id))
			}
		}
	}
	return none
}

// ownership_smartcast_view_copy_missing_clone reports whether `id` is a local copied from
// a smartcast view whose declared type cannot be cloned.
fn (tc &TypeChecker) ownership_smartcast_view_copy_missing_clone(id flat.NodeId) bool {
	view_type := tc.ownership_smartcast_view_copy_type(id) or { return false }
	return tc.ownership_default_clone_missing_method(view_type) != none
}

// ownership_expr_is_shared_view_binding reports whether `id` names a loop view or
// `mut` guard view binding whose value (or smartcast of it) needs destruction.
fn (tc &TypeChecker) ownership_expr_is_shared_view_binding(id flat.NodeId) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) || tc.a.node(clean_id).kind != .ident {
		return false
	}
	name := tc.a.node(clean_id).value
	if !tc.ownership_name_is_loop_view_binding(name)
		&& !tc.ownership_name_is_mut_guard_view_binding(name) {
		return false
	}
	return tc.ownership_type_requires_destruction(tc.ownership_projection_value_type(clean_id))
		|| tc.ownership_smartcast_view_missing_clone(clean_id) != none
		|| tc.ownership_smartcast_view_copy_missing_clone(clean_id)
}

// ownership_interface_cast_source returns the concrete operand of a value cast to an
// interface, such as `Shape(h.r)`.
fn (tc &TypeChecker) ownership_interface_cast_source(id flat.NodeId) ?flat.NodeId {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.nodes[int(id)]
	if node.kind != .cast_expr || node.children_count == 0 {
		return none
	}
	target := tc.resolve_type(id)
	if target is Pointer || unalias_type(target) !is Interface {
		return none
	}
	source_id := tc.a.child(&node, 0)
	if unalias_type(tc.resolve_type(source_id)) is Interface {
		return none
	}
	return source_id
}

// ownership_interface_box_creates_owner reports whether `id` boxes a concrete
// source that needs no destruction into an interface. The box owns its copy, so
// the result is independent of the source. A source that needs destruction keeps
// the existing clone-or-reject handling of the interface cast.
fn (tc &TypeChecker) ownership_interface_box_creates_owner(id flat.NodeId) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	source_id := tc.ownership_interface_cast_source(clean_id) or { return false }
	return !tc.ownership_type_requires_destruction(tc.resolve_type(source_id))
}

// ownership_projection_is_string_view reports whether `id` reads a string view. Unlike
// ownership_borrowed_projection_action, it records no decision for any other value. The
// call itself decides whether a by-value argument is copied; a `mut values[..]` argument
// is only borrowed, so tracking what the call returns must not reject it as a copy.
fn (mut tc TypeChecker) ownership_projection_is_string_view(id flat.NodeId, pos flat.NodeId) bool {
	st := tc.ownership_state()
	if action := st.borrowed_projection_actions[int(id)] {
		return action == .string_view
	}
	clean_id := tc.ownership_unwrap_expr(id)
	if clean_id != id {
		if action := st.borrowed_projection_actions[int(clean_id)] {
			return action == .string_view
		}
	}
	if tc.ownership_expr_is_owned_string_range(clean_id) || !tc.ownership_expr_is_string_view(id) {
		return false
	}
	return tc.ownership_borrowed_projection_action(id, pos) == .string_view
}

// ownership_borrowed_copy_missing_clone returns the type that prevents an independent copy of
// the borrowed value at `id`. A borrowed `IError` is copied with the dynamic error clone that
// failed results already use, and the copy owns its error object, so the receiver can never
// free a shared constant. A constant created by builtin `error()` or `error_with_code()` holds
// a `MessageError`, which that clone always supports. Any other borrowed error can hold any
// error type, so each destructible one must support independent copying.
fn (tc &TypeChecker) ownership_borrowed_copy_missing_clone(id flat.NodeId, typ Type) ?string {
	clean := unalias_type(typ)
	if clean is Interface && (clean.source_type_id() == ownership_source_ierror
		|| clean.source_type_id() == ownership_source_builtin_ierror) {
		if tc.ownership_expr_reads_message_error_const(id) {
			return none
		}
		// Keep the stricter contract for user-defined error constants.
		bad_type_id := tc.ownership_default_clone_missing_ierror_method(!tc.ownership_expr_reads_const_storage(id)) or { return none }
		return flat.source_type_name(bad_type_id)
	}
	clean_id := tc.ownership_unwrap_expr(id)
	if tc.valid_node_id(clean_id) && tc.a.node(clean_id).kind == .selector
		&& tc.ownership_autofree_array_field_is_borrowed(clean_id) {
		// These newly retained fields need an independent copy even in autofree mode.
		// A custom resource must provide clone logic or explicitly opt into IClone.
		mut seen := map[u64]bool{}
		bad_type_id := tc.ownership_default_clone_missing_method_inner(typ, true, mut seen) or { return none }
		return flat.source_type_name(bad_type_id)
	}
	return tc.ownership_default_clone_missing_method(typ)
}

// Ordinary string slices allocate through string.substr; unlike aggregate slices, they do
// not require an additional ownership clone. Dereferences and substr_unsafe retain a view
// into another string. Neither creates an owned string until explicitly copied.
fn (mut tc TypeChecker) ownership_expr_is_string_view(id flat.NodeId) bool {
	mut visited := map[int]bool{}
	return tc.ownership_string_view_source_id(id, mut visited) != flat.empty_node
}

fn (mut tc TypeChecker) ownership_string_view_source_id(id flat.NodeId, mut visited map[int]bool) flat.NodeId {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) || visited[int(clean_id)]
		|| tc.ownership_expr_is_borrowed_projection(clean_id)
		|| unalias_type(tc.resolve_type(clean_id)) !is String {
		return flat.empty_node
	}
	visited[int(clean_id)] = true
	node := tc.a.nodes[int(clean_id)]
	if node.kind == .block && node.value == 'unsafe' {
		return tc.ownership_string_view_source_id(tc.branch_tail_expr_id(clean_id), mut visited)
	}
	if node.kind == .ident && tc.ownership != unsafe { nil }
		&& node.value !in tc.ownership.owned_vars
		&& !tc.ownership_name_is_mut_loop_binding(node.value) {
		for borrows in tc.ownership.borrowed_vars.values() {
			if borrows.any(it.borrower == node.value) {
				return clean_id
			}
		}
	}
	if (node.kind == .index && node.value == 'range'
		&& tc.ownership_string_range_is_borrowed(clean_id))
		|| (node.kind == .prefix && node.op == .mul && node.children_count > 0) {
		return clean_id
	}
	if node.kind == .call && node.children_count > 0 {
		fn_node := tc.a.child_node(&node, 0)
		if fn_node.kind == .selector && fn_node.value == 'substr_unsafe'
			&& fn_node.children_count > 0
			&& unalias_type(unwrap_all_pointers(tc.resolve_type(tc.a.child(fn_node, 0)))) is String {
			if info := tc.resolve_call_info(clean_id, node) {
				if info.name == 'string.substr_unsafe'
					&& tc.ownership_fn_declared_in_builtin(info.name) {
					return clean_id
				}
			}
		}
		if tc.ownership_expr_is_to_owned_call(clean_id)
			|| tc.ownership_expr_is_owned_clone_call(clean_id)
			|| tc.ownership_expr_is_ownership_call(clean_id) {
			return flat.empty_node
		}
		for source in tc.ownership_call_result_sources(clean_id) {
			if source.source_suffix != '' || source.target_suffix != '' {
				continue
			}
			view_id := tc.ownership_string_view_source_id(source.arg_id, mut visited)
			if view_id != flat.empty_node {
				return view_id
			}
		}
	}
	return flat.empty_node
}

// Only a non-gated range directly beneath `&` is lowered through substr_borrowed.
fn (tc &TypeChecker) ownership_string_range_is_borrowed(id flat.NodeId) bool {
	mut current := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(current) || tc.a.node(current).op == .gated_index {
		return false
	}
	for {
		parent_id := tc.direct_parent_id(current)
		if !tc.valid_node_id(parent_id) || parent_id == current {
			return false
		}
		parent := tc.a.node(parent_id)
		if parent.kind == .paren {
			current = parent_id
			continue
		}
		return parent.kind == .prefix && parent.op == .amp
	}
}

pub fn (tc &TypeChecker) ownership_expr_is_owned_string_range(id flat.NodeId) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.node(clean_id)
	return node.kind == .index && node.value == 'range'
		&& unalias_type(tc.resolve_type(clean_id)) is String
		&& !tc.ownership_string_range_is_borrowed(clean_id)
}

// ownership_custom_drops_have_clone reports whether every user-defined destructor that a
// copy of `typ` would duplicate belongs to a type with its own `clone()`. Such a copy can be
// cloned rather than sharing the resource that both copies would release. Strings, options
// and results keep their own copy rules.
fn (tc &TypeChecker) ownership_custom_drops_have_clone(typ Type) bool {
	clean := unalias_type(typ)
	if clean is String || clean is OptionType || clean is ResultType {
		return false
	}
	mut seen := map[u64]bool{}
	return tc.ownership_default_clone_missing_method_inner(typ, true, mut seen) == none
}

// Implicit aggregate cleanup must not shorten a copied value's source lifetime.
// Give each by-value binding its own builtin storage, using the existing clone lowering.
// A `@[manualfree]` body gets no implicit cleanup, so its copies keep their move semantics:
// a clone there would be an owner that nothing releases.
fn (mut tc TypeChecker) ownership_clone_autofree_aggregate_alias(id flat.NodeId, typ Type, aggregate_storage bool) bool {
	if !tc.autofree_mode || !tc.valid_node_id(id) || tc.ownership_cur_fn_is_manualfree()
		|| tc.a.node(tc.ownership_unwrap_expr(id)).kind != .ident
		|| !tc.ownership_type_requires_destruction(typ)
		|| (tc.ownership_drop_target_for_type_name(typ.source_type_id()) != none
			&& !tc.ownership_custom_drops_have_clone(typ)
			&& (!aggregate_storage || !tc.ownership_autofree_copies_string_parameter(id, typ)))
		|| tc.ownership_borrowed_copy_missing_clone(id, typ) != none {
		return false
	}
	tc.ownership_state().borrowed_projection_actions[int(id)] = .clone_value
	return true
}

// An -autofree copy keeps V's aliasing semantics, so moving an owned string from an
// enclosing scope into storage declared in a nested scope would release the source
// when that scope ends, while the source can still be read. Give such storage its own copy.
fn (mut tc TypeChecker) ownership_clone_autofree_outer_scope_string(target_name string, id flat.NodeId, typ Type) bool {
	if !tc.autofree_mode || target_name == '' || !tc.valid_node_id(id)
		|| unalias_type(typ) !is String || tc.ownership_cur_fn_is_manualfree() {
		return false
	}
	clean_id := tc.ownership_unwrap_expr(id)
	node := tc.a.node(clean_id)
	if node.kind != .ident || node.value == '' || node.value !in tc.ownership.owned_vars {
		return false
	}
	root_end := target_name.index_any('.[')
	target_root := if root_end > 0 { target_name[..root_end] } else { target_name }
	source_frame := tc.ownership_decl_frame_index(node.value)
	target_frame := tc.ownership_decl_frame_index(target_root)
	if source_frame < 0 || target_frame <= source_frame {
		return false
	}
	mut st := tc.ownership_state()
	st.borrowed_projection_actions[int(id)] = .clone_value
	st.borrowed_projection_actions[int(clean_id)] = .clone_value
	return true
}

// ownership_clone_heap_literal_param_fields copies each field of a by-value
// parameter that a `&T{...}` literal takes. The heap value can live on after
// the call (-autofree does not free it), but the caller still owns and frees
// the parameter.
fn (mut tc TypeChecker) ownership_clone_heap_literal_param_fields(id flat.NodeId) {
	if !tc.autofree_mode || tc.ownership_effects_disabled() || !tc.valid_node_id(id) {
		return
	}
	node := tc.a.nodes[int(id)]
	for i in 0 .. node.children_count {
		field := tc.a.child_node(&node, i)
		if field.kind != .field_init || field.children_count == 0 {
			continue
		}
		tc.ownership_clone_value_param_field_store('&.${field.value}', tc.a.child(field, 0))
	}
}

// ownership_clone_value_param_field_store makes `x.f = param.g` (or a store in a
// global) copy `param.g` under -autofree, when param is a by-value parameter. The
// caller still owns the parameter and frees the field, but the stored value lives
// on after the call. A store in an `unsafe` block shares the value, as written.
fn (mut tc TypeChecker) ownership_clone_value_param_field_store(target_name string, id flat.NodeId) bool {
	if !tc.autofree_mode || target_name == '' || !tc.valid_node_id(id)
		|| tc.ownership_cur_fn_is_manualfree() || tc.unsafe_depth > 0 {
		return false
	}
	if !target_name.contains_any('.[') && !tc.ownership_autofree_name_outlives_fn(target_name) {
		return false
	}
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) || tc.a.node(clean_id).kind != .selector
		|| !tc.ownership_expr_projects_value_param_storage(clean_id, true) {
		return false
	}
	typ := tc.resolve_type(clean_id)
	if !tc.ownership_type_requires_destruction(typ) {
		return false
	}
	if _ := tc.ownership_borrowed_copy_missing_clone(clean_id, typ) {
		return false
	}
	mut clone_seen := map[u64]bool{}
	if _ := tc.ownership_default_clone_missing_method_inner(typ, false, mut clone_seen) {
		return false
	}
	mut seen := map[u32]bool{}
	if tc.ownership_type_has_handle_drop(typ, mut seen) {
		return false
	}
	mut st := tc.ownership_state()
	st.borrowed_projection_actions[int(id)] = .clone_value
	st.borrowed_projection_actions[int(clean_id)] = .clone_value
	return true
}

// ownership_decl_frame_index returns the scope frame of the current function that
// declares `name`, or -1 when no such frame exists.
fn (tc &TypeChecker) ownership_decl_frame_index(name string) int {
	st := tc.ownership
	for i := st.scope_frames.len - 1; i >= 0; i-- {
		if st.scope_frames[i].cur_fn != st.cur_fn {
			break
		}
		if name in st.scope_frames[i].names {
			return i
		}
	}
	return -1
}

// ownership_cur_fn_is_manualfree reports whether the declaration being checked gets no
// implicit cleanup, in the same way as the transformer's `cur_fn_manualfree`.
fn (tc &TypeChecker) ownership_cur_fn_is_manualfree() bool {
	if !tc.valid_node_id(flat.NodeId(tc.cur_fn_node_id)) {
		return false
	}
	return tc.a.nodes[tc.cur_fn_node_id].skip_ownership_drops()
		|| tc.declaration_has_attribute(flat.NodeId(tc.cur_fn_node_id), 'manualfree')
}

// Autofree's implicit aggregate cleanup releases every field of a live owner. Moving
// an owned field out would leave that root drop and the destination releasing the same
// storage, so give the destination an independent clone instead.
fn (mut tc TypeChecker) ownership_clone_autofree_owned_field_read(id flat.NodeId, name string, target_type Type) bool {
	if !tc.autofree_mode || !tc.valid_node_id(id) || !name.contains('.') {
		return false
	}
	// A `@[manualfree]` body releases its locals itself; keep its field reads shallow.
	// A returned field transfers out of a root that dies with the return, so it stays a move.
	if tc.ownership_cur_fn_is_manualfree() || tc.ownership_expr_is_returned_value(id) {
		return false
	}
	clean_id := tc.ownership_unwrap_expr(id)
	if tc.a.node(clean_id).kind != .selector || tc.ownership_projection_reads_through_pointer(clean_id)
		|| !tc.ownership_projection_has_implicit_drops(clean_id) {
		return false
	}
	root := name.all_before('.').all_before('[')
	st := tc.ownership_state()
	if root == '' || root !in st.owned_vars || root in st.moved_vars
		|| tc.ownership_live_drop_entry(root) == none {
		return false
	}
	mut typ := tc.resolve_type(clean_id)
	clean_typ := unalias_type(typ)
	if clean_typ is OptionType {
		// Only an `or` read that unwraps the payload is cloned; the lowering clones
		// the success value, never the option wrapper itself.
		if unalias_type(target_type) is OptionType {
			return false
		}
		typ = *clean_typ.base_type
	}
	if !tc.ownership_type_requires_destruction(typ)
		|| tc.ownership_borrowed_copy_missing_clone(clean_id, typ) != none {
		return false
	}
	mut st_mut := tc.ownership_state()
	st_mut.borrowed_projection_actions[int(id)] = .clone_value
	if clean_id != id {
		st_mut.borrowed_projection_actions[int(clean_id)] = .clone_value
	}
	return true
}

// ownership_expr_is_returned_value reports whether `id` is the value of a `return`,
// directly or as the success value or branch result of an `or`, `if`, or `match`.
fn (tc &TypeChecker) ownership_expr_is_returned_value(id flat.NodeId) bool {
	mut cur := id
	for _ in 0 .. 64 {
		parent_id := tc.direct_parent_id(cur)
		if !tc.valid_node_id(parent_id) || parent_id == cur {
			return false
		}
		parent := tc.a.node(parent_id)
		match parent.kind {
			.return_stmt {
				return true
			}
			.paren, .or_expr, .if_expr, .match_stmt, .match_branch, .block, .expr_stmt {
				// Only the trailing value of a block can be the returned result.
				if parent.kind in [.block, .match_branch] && parent.children_count > 0
					&& tc.a.child(parent, int(parent.children_count) - 1) != cur {
					return false
				}
				cur = parent_id
			}
			else {
				return false
			}
		}
	}
	return false
}

// ownership_projection_has_implicit_drops reports whether every aggregate that the field
// projection `id` reads from is released field by field. An explicit `drop()` decides
// on its own which fields it releases.
fn (tc &TypeChecker) ownership_projection_has_implicit_drops(id flat.NodeId) bool {
	mut cur := id
	for tc.valid_node_id(cur) {
		node := tc.a.nodes[int(cur)]
		if node.kind == .paren && node.children_count > 0 {
			cur = tc.a.child(&node, 0)
			continue
		}
		if node.kind !in [.selector, .index] || node.children_count == 0 {
			return node.kind == .ident
		}
		base := tc.a.child(&node, 0)
		base_type := unalias_type(tc.resolve_type(base))
		if base_type is Struct && tc.ownership_type_has_explicit_drop(base_type.source_type_id()) {
			return false
		}
		cur = base
	}
	return false
}

fn (tc &TypeChecker) ownership_expr_is_fixed_array_range(id flat.NodeId) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.node(clean_id)
	return node.kind == .index && node.value == 'range' && node.children_count > 0
		&& unalias_type(unwrap_all_pointers(tc.resolve_type(tc.a.child(node, 0)))) is ArrayFixed
}

// ownership_mark_string_view retains a borrowed string's relation to its source owner.
// A normal range slice instead has its own allocation and does not borrow the source.
fn (mut tc TypeChecker) ownership_mark_string_view(target string, id flat.NodeId, pos flat.NodeId) {
	mut st := tc.ownership_state()
	st.owned_vars.delete(target)
	st.owned_var_types.delete(target)
	mut visited := map[int]bool{}
	clean_id := tc.ownership_string_view_source_id(id, mut visited)
	if clean_id == flat.empty_node {
		return
	}
	node := tc.a.nodes[int(clean_id)]
	if node.kind == .ident {
		_ = tc.ownership_alias_borrower(target, node.value, pos)
		return
	}
	if node.kind == .index {
		return
	}
	source_id := if node.kind == .call {
		tc.a.child(tc.a.child_node(&node, 0), 0)
	} else {
		tc.a.child(&node, 0)
	}
	mut source_visited := map[string]bool{}
	tc.ownership_mark_string_view_source(target, source_id, '', pos, mut source_visited)
}

// Follow returned-pointer aliases before retaining a string view's source loan.
fn (mut tc TypeChecker) ownership_mark_string_view_source(target string, source_id flat.NodeId, suffix string, pos flat.NodeId, mut visited map[string]bool) {
	clean_id := tc.ownership_unwrap_expr(source_id)
	key := '${int(clean_id)}:${suffix}'
	if !tc.valid_node_id(clean_id) || visited[key]
		|| tc.ownership_expr_is_borrowed_projection(clean_id) {
		return
	}
	visited[key] = true
	if suffix.len > 0 {
		if projected := tc.ownership_aggregate_projection_expr(clean_id, suffix) {
			tc.ownership_mark_string_view_source(target, projected, '', pos, mut visited)
			return
		}
	}
	source_name := tc.ownership_expr_ident_name(clean_id)
	if source_name.len > 0 && tc.ownership_alias_borrower(target, source_name + suffix, pos) {
		return
	}
	name := tc.ownership_borrowed_name(clean_id)
	if name.len > 0 && suffix.len == 0 {
		tc.ownership_add_borrow(name, target, pos, false)
		return
	}
	node := tc.a.node(clean_id)
	if node.kind == .call {
		for source in tc.ownership_call_result_projection_sources(clean_id, suffix) {
			if source.target_suffix.len == 0 {
				tc.ownership_mark_string_view_source(target, source.arg_id, source.source_suffix, pos, mut visited)
			}
		}
		return
	}
	if node.kind == .prefix && node.op in [.amp, .mul] && node.children_count > 0 {
		tc.ownership_mark_string_view_source(target, tc.a.child(node, 0), suffix, pos, mut visited)
		return
	}
	if node.kind in [.if_expr, .match_stmt, .or_expr] {
		start := if node.kind == .or_expr { 0 } else { 1 }
		for i in start .. int(node.children_count) {
			child_id := tc.a.child(node, i)
			branch_id := if node.kind == .or_expr && i == 0 {
				child_id
			} else {
				tc.branch_tail_expr_id(child_id)
			}
			tc.ownership_mark_string_view_source(target, branch_id, suffix, pos, mut visited)
		}
		return
	}
	if source_name.len > 0 {
		tc.ownership_add_borrow(source_name + suffix, target, pos, false)
	}
}

// A borrowed string stored in an aggregate or returned by value must retain the existing
// independent-clone behavior. Range slices already have an independent allocation.
fn (mut tc TypeChecker) ownership_clone_escaping_string_view(id flat.NodeId) {
	mut visited := map[int]bool{}
	view_id := tc.ownership_string_view_source_id(id, mut visited)
	if view_id == flat.empty_node {
		return
	}
	clean_id := tc.ownership_unwrap_expr(id)
	if tc.a.nodes[int(view_id)].kind == .index {
		return
	}
	mut st := tc.ownership_state()
	st.borrowed_projection_actions[int(id)] = .clone_value
	st.borrowed_projection_actions[int(clean_id)] = .clone_value
}

// ownership_expr_is_smartcast_variant_ident recognizes an implicit projection
// from retained sum/interface storage without reinterpreting pointer values.
fn (tc &TypeChecker) ownership_expr_is_smartcast_variant_ident(id flat.NodeId) bool {
	if !tc.valid_node_id(id) || tc.a.node(id).kind != .ident {
		return false
	}
	declared := tc.declared_smartcast_receiver_type(id) or { return false }
	clean_declared := unalias_type(declared)
	if clean_declared !is SumType && clean_declared !is Interface {
		return false
	}
	return !semantic_types_equal(clean_declared, unalias_type(tc.resolve_type(id)))
}

// Autofree copies value sums out of retained indexed storage. Direct pointer sums keep
// their existing transfer/borrow policy, and strict ownership still records moves.
fn (tc &TypeChecker) ownership_autofree_indexed_sum_copy(id flat.NodeId, typ Type) bool {
	sum := unalias_type(typ)
	if !tc.autofree_mode || sum !is SumType || tc.ownership_expr_ident_name(id).len == 0 {
		return false
	}
	sum_name := sum.source_type_id()
	for variant in tc.sum_types.type_ids(tc.sum_base_name(sum_name)) or { return false } {
		concrete_variant := tc.concrete_sum_variant_name(sum_name, variant)
		if unalias_type(tc.parse_type(concrete_variant)) is Pointer {
			return false
		}
	}
	mut current := id
	for tc.valid_node_id(current) {
		node := tc.a.node(current)
		if node.kind in [.paren, .cast_expr, .expr_stmt] && node.children_count > 0 {
			current = tc.a.child(node, 0)
			continue
		}
		if node.kind !in [.selector, .index] || node.children_count == 0 {
			break
		}
		base := tc.a.child(node, 0)
		if node.kind == .index && node.value != 'range' {
			container := unalias_type(unwrap_all_pointers(tc.resolve_type(base)))
			if container is Array || container is ArrayFixed || container is Map {
				return true
			}
		}
		current = base
	}
	return false
}

// A retained field of an unnamed call result needs its own clone before the
// temporary's other fields can be destroyed. Propagation and fallback wrappers
// do not give the selected value an independent owner.
fn (tc &TypeChecker) ownership_autofree_temporary_projection_copy(id flat.NodeId, typ Type) bool {
	if !tc.autofree_mode || !tc.valid_node_id(id) {
		return false
	}
	mut current := tc.ownership_unwrap_expr(id)
	if tc.a.node(current).kind !in [.selector, .index] { return false }
	for tc.valid_node_id(current) {
		node := tc.a.node(current)
		// `f()[i]` selects an element of the unnamed array.
		if node.kind == .index && node.children_count == 2 && node.value != 'range'
			&& node.op != .gated_index
			&& unalias_type(tc.resolve_type(tc.a.child(node, 0))) is Array {
			current = tc.a.child(node, 0)
			continue
		}
		if node.kind in [.selector, .paren, .expr_stmt, .or_expr] && node.children_count > 0 {
			current = tc.a.child(node, 0)
			continue
		}
		if node.kind != .call || unalias_type(tc.resolve_type(current)) is Pointer {
			return false
		}
		// A custom resource must supply an actual clone before both the
		// original temporary and its selected copy can be destroyed.
		mut seen := map[u64]bool{}
		return tc.ownership_default_clone_missing_method_inner(typ, true, mut seen) == none
	}
	return false
}

// ownership_mut_param_deref_source returns the `mut` parameter that `id` dereferences
// directly, as `*dst` does. The dereference is a view of the caller's variable, so a
// binding of it must not take an owning clone of the parameter's storage.
fn (tc &TypeChecker) ownership_mut_param_deref_source(id flat.NodeId) ?string {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return none
	}
	node := tc.a.nodes[int(clean_id)]
	if node.kind != .prefix || node.op != .mul || node.children_count == 0 {
		return none
	}
	base_id := tc.ownership_unwrap_expr(tc.a.child(&node, 0))
	if !tc.valid_node_id(base_id) {
		return none
	}
	base := tc.a.nodes[int(base_id)]
	if base.kind == .ident && tc.visible_mut_param_binding_owns_name(base.value) {
		return base.value
	}
	return none
}

// ownership_expr_borrows_storage reports whether `id` reads storage another value keeps
// owning and therefore cannot be moved. Autofree retains indexed value-sum sources;
// other directly-held fields keep their move semantics. Cloneability is checked separately.
fn (tc &TypeChecker) ownership_expr_borrows_storage(id flat.NodeId) bool {
	if tc.ownership == unsafe { nil } {
		return false
	}
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.nodes[int(clean_id)]
	if node.kind == .cast_expr && node.children_count > 0 {
		// An interface init or alias conversion copies its source into a new
		// owner. The copy borrows whatever storage the source borrowed from, so
		// it must obey the same clone-or-reject rules as any by-value use.
		source_id := tc.a.child(&node, 0)
		return tc.ownership_expr_borrows_storage(source_id)
			&& tc.ownership_type_requires_destruction(tc.resolve_type(source_id))
	}
	if node.kind !in [.ident, .selector, .index, .prefix, .as_expr] {
		return false
	}
	is_field := node.kind == .selector && node.children_count > 0 && node.value.len > 0
	is_slice := node.kind == .index && node.value == 'range'
	if is_slice && tc.ownership_expr_is_owned_string_range(clean_id) {
		return false
	}
	is_index := node.kind == .index && node.value != 'range' && node.children_count > 0
	is_deref := node.kind == .prefix && node.op == .mul && node.children_count > 0
	// In autofree a map keeps owning its slots, so a value read from one is a copy of
	// storage that the map still destroys: it must be cloned or rejected, never released
	// twice. Strict ownership keeps move semantics for map reads.
	// A value that can't be cloned (see ownership_autofree_index_read_moves) keeps moving
	// out of its slot instead; ownership_mark_index_move_read_in reports the types that
	// can't move either, with a container-specific diagnostic.
	if tc.autofree_mode && is_index && unalias_type(tc.resolve_type(tc.a.child(&node, 0))) is Map {
		value_type := tc.ownership_projection_value_type(clean_id)
		return tc.ownership_type_requires_destruction(value_type)
			&& !tc.ownership_autofree_index_read_moves(value_type)
	}
	// A sum-type/interface cast from retained named storage copies its payload. An owned
	// rvalue such as `make_entry() as T` instead transfers the projected payload.
	variant_source_id := if node.kind == .as_expr && node.children_count > 0 {
		tc.a.child(&node, 0)
	} else {
		flat.empty_node
	}
	is_variant_cast := variant_source_id != flat.empty_node
		&& tc.ownership_expr_ident_name(variant_source_id).len > 0
		&& unwrap_pointer(tc.resolve_type(variant_source_id)) == tc.resolve_type(variant_source_id)
	if is_variant_cast {
		source_name := tc.ownership_expr_ident_name(variant_source_id)
		if source_name.len > 0 && source_name !in tc.ownership.owned_vars
			&& unalias_type(tc.resolve_type(variant_source_id)) is Interface {
			// Casting an interface view to another interface only relabels the shared
			// heap box: there is no owner to copy or move.
			return false
		}
	}
	is_const_read := tc.ownership_expr_reads_const_storage(clean_id)
	if is_const_read && tc.ownership_expr_reads_error_sentinel(clean_id) {
		return false
	}
	is_smartcast_variant := tc.ownership_expr_is_smartcast_variant_ident(clean_id)
	if is_smartcast_variant {
		name := tc.ownership_expr_ident_name(clean_id)
		if name.len > 0 && name in tc.ownership.owned_vars {
			// The smartcast payload belongs to storage this function owns, so
			// returning or passing it transfers the owner. There is no retained
			// storage to copy from.
			return false
		}
	}
	// A `for mut` binding reads its container slot through a pointer, like `*ptr`.
	// A non-clonable `for` value binding is a shallow view of its container slot.
	// A `mut` optional guard over pointer-reached storage aliases that storage too.
	is_loop_binding := node.kind == .ident && (tc.ownership_name_is_mut_loop_binding(node.value)
		|| tc.ownership_name_is_loop_view_binding(node.value)
		|| tc.ownership_name_is_mut_guard_view_binding(node.value))
	if !is_field && !is_slice && !is_index && !is_deref && !is_variant_cast && !is_smartcast_variant
		&& !is_const_read && !is_loop_binding {
		return false
	}
	typ := tc.ownership_projection_value_type(clean_id)
	if !tc.ownership_type_requires_destruction(typ) {
		return false
	}
	if is_slice || is_deref || is_variant_cast || is_smartcast_variant || is_const_read
		|| is_loop_binding {
		return true
	}
	return (is_field && tc.ownership_autofree_array_field_is_borrowed(clean_id))
		|| tc.ownership_autofree_indexed_sum_copy(clean_id, typ)
		|| tc.ownership_autofree_temporary_projection_copy(clean_id, typ)
		|| tc.ownership_projection_reads_through_pointer(clean_id)
		|| tc.ownership_autofree_owned_array_element_read(clean_id, typ)
}

// Autofree releases an owned local array together with all of its elements, so a value
// read from one of them cannot be moved out. Copy it, so that a returned or stored
// element outlives the array. A type without a clone keeps the previous behavior, and
// so does a type with its own `free()` that may hold a resource handle but has no
// `clone()` (see ownership_type_has_handle_drop): a default copy would share the handle,
// so the element moves out and is released once.
fn (tc &TypeChecker) ownership_autofree_owned_array_element_read(id flat.NodeId, typ Type) bool {
	if !tc.autofree_mode {
		return false
	}
	mut current := id
	mut has_index := false
	for _ in 0 .. 64 {
		if !tc.valid_node_id(current) {
			return false
		}
		node := tc.a.node(current)
		match node.kind {
			.paren, .selector {
				if node.children_count == 0 {
					return false
				}
				current = tc.a.child(node, 0)
			}
			.index {
				if node.value == 'range' || node.children_count == 0 {
					return false
				}
				base := tc.a.child(node, 0)
				base_type := unalias_type(tc.resolve_type(base))
				if base_type !is Array && base_type !is ArrayFixed {
					return false
				}
				has_index = true
				current = base
			}
			.ident {
				if !has_index || node.value !in tc.ownership.owned_vars
					|| tc.ownership_default_clone_missing_method(typ) != none {
					return false
				}
				mut seen := map[u32]bool{}
				return !tc.ownership_type_has_handle_drop(typ, mut seen)
			}
			else {
				return false
			}
		}
	}
	return false
}

fn (tc &TypeChecker) ownership_autofree_array_field_is_borrowed(id flat.NodeId) bool {
	if !tc.autofree_mode || tc.ownership_expr_ident_name(id) == '' {
		return false
	}
	mut cur := tc.ownership_unwrap_expr(id)
	for tc.valid_node_id(cur) {
		node := tc.a.nodes[int(cur)]
		if node.kind == .index && node.children_count > 0 {
			base_type := unalias_type(tc.resolve_type(tc.a.child(&node, 0)))
			return base_type is Array || base_type is ArrayFixed
		}
		if node.kind !in [.selector, .paren, .cast_expr, .expr_stmt] || node.children_count == 0 {
			return false
		}
		cur = tc.a.child(&node, 0)
	}
	return false
}

// ownership_expr_reads_const_storage reports whether an expression directly names a constant
// or projects through storage rooted in one. Module selectors are resolved through the
// checker's constant table, while local identifiers retain precedence over same-named consts.
fn (tc &TypeChecker) ownership_expr_reads_const_storage(id flat.NodeId) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return false
	}
	node := tc.a.nodes[int(clean_id)]
	if node.kind == .ident {
		return tc.ownership_ident_names_const(node.value)
	}
	if node.kind == .selector && node.children_count > 0 {
		base_id := tc.a.child(&node, 0)
		if !tc.valid_node_id(base_id) {
			return false
		}
		base_node := tc.a.nodes[int(base_id)]
		if base_node.kind == .ident && !tc.ident_resolves_to_value(base_node.value) {
			if _ := tc.selector_const_type(node) {
				return true
			}
		}
		return tc.ownership_expr_reads_const_storage(base_id)
	}
	if node.kind == .index && node.children_count > 0 {
		return tc.ownership_expr_reads_const_storage(tc.a.child(&node, 0))
	}
	return false
}

// ownership_ident_names_const reports whether `name` (qualified or not) refers to a module
// constant.
fn (tc &TypeChecker) ownership_ident_names_const(name string) bool {
	if name == '' {
		return false
	}
	if tc.ident_resolves_to_value(name) {
		return false
	}
	if name in tc.const_types {
		return true
	}
	qname := tc.qualify_name(name)
	return qname != name && qname in tc.const_types
}

fn (tc &TypeChecker) ownership_expr_reads_error_sentinel(id flat.NodeId) bool {
	key := tc.ownership_expr_const_key(id) or { return false }
	for const_key in tc.ownership_const_alias_chain(key) {
		if const_key.all_after_last('.') == 'error_sentinel'
			&& (tc.const_modules[const_key] or { '' }) == 'builtin' {
			return true
		}
	}
	return false
}

// ownership_expr_reads_message_error_const reports whether `id` names a module-level error
// constant whose value comes from builtin `error()` or `error_with_code()`, directly or
// through other constants. Such a constant always holds a `MessageError`.
fn (tc &TypeChecker) ownership_expr_reads_message_error_const(id flat.NodeId) bool {
	key := tc.ownership_expr_const_key(id) or { return false }
	chain := tc.ownership_const_alias_chain(key)
	if chain.len == 0 {
		return false
	}
	root := chain.last()
	expr_id := tc.const_exprs[root] or { return false }
	return tc.ownership_call_is_builtin_error_ctor(tc.ownership_unwrap_expr(expr_id),
		tc.const_modules[root] or { '' })
}

// ownership_call_is_builtin_error_ctor reports whether the call `id`, written in module
// `module_name`, is builtin `error()` or `error_with_code()`. Both create a `MessageError`.
fn (tc &TypeChecker) ownership_call_is_builtin_error_ctor(id flat.NodeId, module_name string) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind != .call || node.children_count == 0 {
		return false
	}
	fn_node := tc.a.child_node(&node, 0)
	if fn_node.kind != .ident || fn_node.value !in ['error', 'error_with_code'] {
		return false
	}
	// A function of the same name in the constant's own module shadows the builtin one.
	if module_name !in ['', 'main', 'builtin']
		&& '${module_name}.${fn_node.value}' in tc.fn_ret_types {
		return false
	}
	return (tc.fn_type_modules[fn_node.value] or { '' }) == 'builtin'
}

// ownership_expr_const_key returns the constant table key of the constant that `id` names.
fn (tc &TypeChecker) ownership_expr_const_key(id flat.NodeId) ?string {
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return none
	}
	node := tc.a.nodes[int(clean_id)]
	if node.kind == .ident {
		return tc.const_key_for_name(node.value)
	}
	if node.kind == .selector && node.children_count > 0 {
		base := tc.a.child_node(&node, 0)
		if base.kind != .ident || tc.ident_resolves_to_value(base.value) {
			return none
		}
		module_name := tc.resolve_import_alias(base.value) or { base.value }
		key := '${module_name}.${node.value}'
		if key in tc.const_types {
			return key
		}
	}
	return none
}

// ownership_const_alias_chain lists `key` followed by the constants it is initialized from
// through plain aliases (`const my_err = net.err_timed_out`), ending at the defining constant.
fn (tc &TypeChecker) ownership_const_alias_chain(key string) []string {
	mut chain := []string{}
	mut current := key
	for current != '' && current !in chain {
		chain << current
		current = tc.ownership_const_alias_target(current)
	}
	return chain
}

// ownership_const_alias_target returns the key of the constant that directly initializes the
// constant `key`, or an empty string when its initializer is not another constant.
fn (tc &TypeChecker) ownership_const_alias_target(key string) string {
	owner := tc.const_modules[key] or { '' }
	expr_id := tc.const_exprs[key] or { return '' }
	clean_id := tc.ownership_unwrap_expr(expr_id)
	if !tc.valid_node_id(clean_id) {
		return ''
	}
	node := tc.a.nodes[int(clean_id)]
	if node.kind == .ident {
		module_key := if owner.len > 0 { '${owner}.${node.value}' } else { node.value }
		if module_key in tc.const_types {
			return module_key
		}
		return tc.const_key_for_name(node.value) or { '' }
	}
	if node.kind == .selector && node.children_count > 0 {
		base := tc.a.child_node(&node, 0)
		if base.kind != .ident {
			return ''
		}
		module_name := tc.resolve_import_alias(base.value) or { base.value }
		next_key := '${module_name}.${node.value}'
		if next_key in tc.const_types {
			return next_key
		}
	}
	return ''
}

// ownership_mark_returned_value_param_projection records a clone for a returned field or
// element of a by-value parameter, or a directly returned struct value receiver. Under
// autofree the parameter borrows the caller's storage, while the result has its own owner.
fn (mut tc TypeChecker) ownership_mark_returned_value_param_projection(id flat.NodeId) {
	if !tc.autofree_mode {
		return
	}
	clean_id := tc.ownership_unwrap_expr(id)
	if !tc.valid_node_id(clean_id) {
		return
	}
	mut st := tc.ownership_state()
	if int(id) in st.borrowed_projection_actions
		|| int(clean_id) in st.borrowed_projection_actions {
		return
	}
	if tc.ownership_mark_returned_assoc_param_base(clean_id) {
		return
	}
	typ := tc.resolve_type(clean_id)
	// The caller frees its argument also when it passes an owned value for this part.
	if !tc.ownership_expr_projects_value_param_storage(clean_id, true) {
		if !(tc.ownership_autofree_copies_returned_receiver(st.cur_fn, clean_id, typ)
			|| tc.ownership_autofree_returns_string_param_copy_in_body(clean_id, typ)
			|| tc.ownership_autofree_returns_value_param_copy_in_body(clean_id, typ)
			|| tc.ownership_autofree_returns_mixed_param_copy_in_body(clean_id, typ))
			|| !tc.ownership_reads_visible_value_parameter(clean_id) {
			return
		}
	}
	if !tc.ownership_type_requires_destruction(typ) {
		return
	}
	if _ := tc.ownership_borrowed_copy_missing_clone(clean_id, typ) {
		return
	}
	st.borrowed_projection_actions[int(id)] = .clone_value
	st.borrowed_projection_actions[int(clean_id)] = .clone_value
}

// A returned struct update of a by-value parameter (`return T{...p}`) keeps the
// fields that it does not replace, so it copies them, as `return p` does: the
// caller still frees its argument.
fn (mut tc TypeChecker) ownership_mark_returned_assoc_param_base(id flat.NodeId) bool {
	node := tc.a.node(id)
	if node.kind != .assoc || node.children_count == 0 {
		return false
	}
	raw_base_id := tc.a.child(node, 0)
	if tc.ownership_assoc_copies_reference(raw_base_id) {
		return true
	}
	base_id := tc.ownership_unwrap_expr(raw_base_id)
	if !tc.valid_node_id(base_id) || tc.a.node(base_id).kind != .ident
		|| !tc.ownership_reads_visible_value_parameter(base_id) {
		return false
	}
	typ := tc.resolve_type(base_id)
	if !tc.ownership_type_requires_destruction(typ)
		|| !tc.ownership_autofree_copies_value_parameter(base_id, typ) {
		return false
	}
	mut st := tc.ownership_state()
	st.borrowed_projection_actions[int(raw_base_id)] = .clone_value
	st.borrowed_projection_actions[int(base_id)] = .clone_value
	return true
}

// ownership_expr_projects_value_param reports whether `id` reads a field or element held
// directly by a visible by-value parameter, rather than by an owned descendant or a local
// that shadows the parameter's name.
fn (tc &TypeChecker) ownership_expr_projects_value_param(id flat.NodeId) bool {
	return tc.ownership_expr_projects_value_param_storage(id, false)
}

// ownership_expr_projects_value_param_storage is ownership_expr_projects_value_param, and
// with `allow_owned` it also accepts a parameter whose fields a caller passes as owned
// values. Under -autofree the caller frees its argument in that case too.
fn (tc &TypeChecker) ownership_expr_projects_value_param_storage(id flat.NodeId, allow_owned bool) bool {
	mut cur := id
	mut has_projection := false
	for tc.valid_node_id(cur) {
		node := tc.a.nodes[int(cur)]
		if node.kind == .paren && node.children_count > 0 {
			cur = tc.a.child(&node, 0)
			continue
		}
		if node.kind == .ident {
			if !has_projection || (!allow_owned && node.value in tc.ownership.owned_vars) {
				return false
			}
			param_owner := tc.fn_context.value_param_owners[node.value] or { return false }
			owner := tc.cur_scope.lookup_owner_id(flat.source_type_id(node.value)) or {
				return false
			}
			return voidptr(owner.scope) == voidptr(param_owner.scope)
				&& owner.index == param_owner.index && owner.generation == param_owner.generation
		}
		is_field := node.kind == .selector && node.value.len > 0
		is_index := node.kind == .index && node.value != 'range'
		if (!is_field && !is_index) || node.children_count == 0 {
			return false
		}
		name := tc.ownership_expr_ident_name(cur)
		if !allow_owned && name.len > 0 && name in tc.ownership.owned_vars {
			return false
		}
		base := tc.a.child(&node, 0)
		base_type := tc.resolve_type(base)
		if unwrap_pointer(base_type) != base_type {
			return false
		}
		has_projection = true
		cur = base
	}
	return false
}

// ownership_projection_reads_through_pointer reports whether the field read at `id` projects
// through a pointer/reference base — a `mut` receiver or `&`/`mut` binding whose storage is
// owned elsewhere and can be rotated or freed later. Such a field is copied (cloned); a field
// of a directly-held value keeps its move semantics. The check uses only node-annotated types
// so the checker and transformer agree without a shared per-node map.
fn (tc &TypeChecker) ownership_projection_reads_through_pointer(id flat.NodeId) bool {
	mut cur := id
	for tc.valid_node_id(cur) {
		node := tc.a.nodes[int(cur)]
		if node.kind in [.paren, .cast_expr, .expr_stmt] && node.children_count > 0 {
			cur = tc.a.child(&node, 0)
			continue
		}
		if node.kind in [.selector, .index] && node.children_count > 0 {
			base := tc.a.child(&node, 0)
			base_type := tc.resolve_type(base)
			if unwrap_pointer(base_type) != base_type {
				return true
			}
			base_node := tc.a.nodes[int(base)]
			if base_node.kind == .ident
				&& (tc.visible_mut_param_binding_owns_name(base_node.value)
					|| tc.ownership_name_is_mut_loop_binding(base_node.value)) {
				return true
			}
			cur = base
			continue
		}
		if node.kind == .prefix && node.op == .mul {
			return true
		}
		break
	}
	return false
}

// ownership_guard_read_moves_value reports whether an optional/result guard binding
// consumed the addressable wrapper at `id`. The transformer clears that source after
// materializing the moved wrapper so its storage cannot destroy the payload again.
pub fn (tc &TypeChecker) ownership_guard_read_moves_value(id flat.NodeId) bool {
	return int(id) >= 0 && tc.ownership != unsafe { nil } && tc.ownership.guard_move_reads[int(id)]
}

// ownership_guard_drops_blank_slot reports whether payload slot `slot` of the guard `id`
// is owned but bound to `_`. The transformer drops such a slot when the guard succeeds.
pub fn (tc &TypeChecker) ownership_guard_drops_blank_slot(id flat.NodeId, slot int) bool {
	if int(id) < 0 || slot < 0 || slot >= 64 || tc.ownership == unsafe { nil } {
		return false
	}
	slots := tc.ownership.guard_call_slots[int(id)] or { return false }
	return slots.drops & (u64(1) << slot) != 0
}

// ownership_guard_clones_slot reports whether the binding of payload slot `slot` of the
// guard `id` must copy its value, because a dropped `_` slot may share its storage.
pub fn (tc &TypeChecker) ownership_guard_clones_slot(id flat.NodeId, slot int) bool {
	if int(id) < 0 || slot < 0 || slot >= 64 || tc.ownership == unsafe { nil } {
		return false
	}
	slots := tc.ownership.guard_call_slots[int(id)] or { return false }
	return slots.clones & (u64(1) << slot) != 0
}

// ownership_assignment_reinitializes_moved_value reports whether the previous value
// was moved or is a borrowed string header. The transformer uses this to avoid
// dropping storage owned by another value when the assignment replaces the binding.
// `id` is the assignment, or one target of a multiple assignment.
pub fn (tc &TypeChecker) ownership_assignment_reinitializes_moved_value(id flat.NodeId) bool {
	return int(id) >= 0 && tc.ownership != unsafe { nil }
		&& tc.ownership.skip_drop_before_assign[int(id)]
}

fn (mut tc TypeChecker) ownership_owned_dynamic_overlap_names(source_name string) []string {
	if source_name == '' {
		return []string{}
	}
	st := tc.ownership_state()
	source_dynamic := ownership_storage_key_has_dynamic_index(source_name)
	mut names := []string{}
	for owned_name, _ in st.owned_vars {
		owned_dynamic := ownership_storage_key_has_dynamic_index(owned_name)
		if !source_dynamic && !owned_dynamic {
			continue
		}
		if source_dynamic && ownership_storage_key_is_descendant(source_name, owned_name) {
			continue
		}
		// `xs[*].field` reads a part of the element `xs[0]`, not the whole element.
		if source_dynamic && ownership_storage_key_dynamic_projection_of(source_name, owned_name) {
			continue
		}
		if ownership_storage_keys_overlap(source_name, owned_name) {
			names << owned_name
		}
	}
	names.sort()
	return names
}

fn (mut tc TypeChecker) ownership_report_moved(name string, info MovedVar, id flat.NodeId) {
	// Autofree retains V1's aliasing semantics. It still records moves to choose
	// one cleanup owner, but using an earlier alias is not a source-level error.
	if tc.autofree_mode {
		return
	}
	tname := if info.type_name != 0 { info.type_name_text() } else { 'string' }
	mut msg := 'use of moved value: `${name}`'
	msg += '; move occurs because `${name}` has type `${tname}`, which does not implement `Copy`'
	if info.is_fn_call {
		msg += '; value moved into function `${info.fn_name}`'
	} else {
		msg += '; value moved to `${info.moved_to}`'
	}
	if info.suggest_clone {
		msg += '; consider cloning the value'
	}
	tc.record_error(.assignment_mismatch, msg, id)
}

fn (mut tc TypeChecker) ownership_check_reassign(name string, pos flat.NodeId) {
	if conflict := tc.ownership_borrow_conflict(name, pos) {
		msg := if conflict.name == name {
			'cannot assign to `${name}` because it is borrowed by `${conflict.borrow.borrower}`'
		} else {
			'cannot assign to `${name}` because `${conflict.name}` is borrowed by `${conflict.borrow.borrower}`'
		}
		tc.record_error(.assignment_mismatch, msg, pos)
	}
}

fn (mut tc TypeChecker) ownership_borrow_conflict(name string, pos flat.NodeId) ?OwnershipBorrowConflict {
	st := tc.ownership_state()
	if borrows := st.borrowed_vars[name] {
		for borrow in borrows {
			if !tc.ownership_loan_ends_before(borrow, borrows, pos) {
				return OwnershipBorrowConflict{
					name:   name
					borrow: borrow
				}
			}
		}
	}
	for borrowed_name, borrows in st.borrowed_vars {
		if borrowed_name == name || borrows.len == 0 || !ownership_storage_keys_overlap(name, borrowed_name) {
			continue
		}
		for borrow in borrows {
			if !tc.ownership_loan_ends_before(borrow, borrows, pos) {
				return OwnershipBorrowConflict{
					name:   borrowed_name
					borrow: borrow
				}
			}
		}
	}
	return none
}

// Only inspect lifetimes when a move or write would otherwise conflict. Keep the
// loan in the branch snapshot: a sibling path may still use the same borrower.
// A mutable loan ends the same way: its earlier uses may only read through it.
fn (tc &TypeChecker) ownership_loan_ends_before(borrow BorrowInfo, loans []BorrowInfo, pos flat.NodeId) bool {
	if !tc.valid_node_id(borrow.pos) || !tc.valid_node_id(pos) {
		return false
	}
	decl := tc.a.node(borrow.pos)
	if decl.kind != .decl_assign || decl.children_count != 2 || decl.value == 'static' {
		return false
	}
	lhs := tc.a.child_node(decl, 0)
	if lhs.kind != .ident || lhs.value == '_' || (lhs.value != borrow.borrower
		&& !ownership_storage_key_is_descendant(borrow.borrower, lhs.value)) {
		return false
	}
	// An implicit destructor may still read the reference on scope exit. An
	// aggregate that stores the reference as a plain pointer releases none of
	// the borrowed storage, so the loan can still end at its last use.
	typ := unalias_type(tc.resolve_type(tc.a.child(decl, 1)))
	if typ is Pointer {
	} else if typ is Struct {
		if tc.ownership_type_requires_destruction(typ) {
			return false
		}
	} else if !tc.ownership_loan_aggregate_stores_reference(typ, borrow, lhs.value) {
		return false
	}
	mut current := pos
	mut budget := 8192
	mut in_stmt := true
	scan := OwnershipLoanScan{
		loan: true
	}
	for _ in 0 .. 128 {
		parent_id := tc.direct_parent_id(current)
		if !tc.valid_node_id(parent_id) || parent_id == current {
			return false
		}
		parent := tc.a.node(parent_id)
		match parent.kind {
			.fn_decl, .block, .match_branch, .for_stmt, .for_in_stmt {
				if in_stmt && !tc.ownership_loan_uses_safe(current, lhs.value, false, false, scan, 0, mut budget) {
					return false
				}
				in_stmt = false
				// A loop body is a block that runs again. Its header is not part of it.
				is_loop := parent.kind in [.for_stmt, .for_in_stmt]
				first := match parent.kind {
					.for_stmt { 3 }
					.for_in_stmt { parent.value.int() }
					else { 0 }
				}
				mut passed := false
				mut declared := false
				for i in first .. parent.children_count {
					child := tc.a.child(parent, i)
					if child == current {
						passed = true
					} else if child == borrow.pos {
						if passed { return false }
						declared = true
					} else if declared && !passed && !borrow.is_mut && typ is Pointer
						&& tc.ownership_tracked_pointer_copy(child, lhs.value, loans, mut budget) {
						continue
					} else if !tc.ownership_loan_uses_safe(child, lhs.value, !passed, true, scan, 0, mut budget) {
						return false
					}
				}
				// Without its declaration in the body, a loop's back edge makes the
				// borrower's earlier uses live again. With it, each iteration declares
				// a new borrower and the previous one is dead.
				if !passed || declared || is_loop || parent.kind == .fn_decl {
					return passed && declared
				}
			}
			.if_expr, .match_stmt {
				// The other branch bodies are unreachable here. Earlier match
				// patterns can run even when their bodies are skipped.
				if in_stmt || parent.children_count == 0 || tc.a.child(parent, 0) == current
					|| !tc.ownership_loan_uses_safe(tc.a.child(parent, 0), lhs.value, false, false, scan, 0, mut budget) {
					return false
				}
				if parent.kind == .match_stmt {
					for i in 1 .. parent.children_count {
						branch_id := tc.a.child(parent, i)
						if branch_id == current { break }
						branch := tc.a.node(branch_id)
						for j in 0 .. branch.value.int() {
							if !tc.ownership_loan_uses_safe(tc.a.child(branch, j), lhs.value, false, false, scan, 0, mut budget) {
								return false
							}
						}
					}
				}
			}
			.expr_stmt {}
			.call, .assign, .decl_assign, .selector_assign, .index_assign, .return_stmt, .paren {
				if !in_stmt { return false }
			}
			else {
				// In particular a loop back edge can make an earlier read live.
				return false
			}
		}
		current = parent_id
	}
	return false
}

// ownership_loan_aggregate_stores_reference reports whether aggregate `typ`
// stores the loan `borrow` of `owner` as a plain reference at the loan's
// projected element, so dropping the aggregate frees none of the borrowed
// storage. Only containers whose elements need no destruction are accepted; a
// struct path keeps the older, stricter rule in ownership_loan_ends_before.
fn (tc &TypeChecker) ownership_loan_aggregate_stores_reference(typ Type, borrow BorrowInfo, owner string) bool {
	clean := unalias_type(typ)
	elem := match clean {
		Array { clean.elem_type }
		ArrayFixed { clean.elem_type }
		Map { clean.value_type }
		else { return false }
	}
	// Dropping an element that owns storage or implements Drop may still read the
	// reference at scope exit. Every struct on the projected path is part of the
	// element, so checking the element covers the whole path.
	if tc.ownership_type_requires_destruction(unalias_type(elem)) {
		return false
	}
	if !borrow.borrower.starts_with(owner) {
		return false
	}
	stored := tc.returned_receiver_projection_type(clean, borrow.borrower[owner.len..]) or {
		return false
	}
	return unalias_type(stored) is Pointer
}

// A direct copy t := s is checked independently only when the same owner
// still has a loan for t at this exact declaration. Any escape of t keeps
// that loan live, even when the original pointer s has no later reads.
fn (tc &TypeChecker) ownership_tracked_pointer_copy(id flat.NodeId, name string, loans []BorrowInfo, mut budget int) bool {
	if !tc.valid_node_id(id) { return false }
	node := tc.a.node(id)
	if node.kind != .decl_assign || node.children_count != 2 || node.value == 'static' {
		return false
	}
	lhs := tc.a.child_node(node, 0)
	rhs := tc.a.child_node(node, 1)
	if lhs.kind != .ident || lhs.value in ['_', name] || rhs.kind != .ident || rhs.value != name {
		return false
	}
	for loan in loans {
		budget--
		if budget < 0 { return false }
		if loan.pos == id && loan.borrower == lhs.value && !loan.is_mut {
			return true
		}
	}
	return false
}

// OwnershipLoanScan selects the rules ownership_loan_uses_safe applies.
struct OwnershipLoanScan {
	// loan also allows reads that produce a value holding no reference: a smartcast
	// check, a declaration or a return of such a value, or a method call (see
	// ownership_loan_method_call_reads). Such a value cannot keep the borrowed one.
	loan bool
	// In a method body scanned from a caller, expression types are not recorded, so
	// `name_type` (the receiver's declared type) types the projections of `name`, and
	// `returns_no_ref` holds when the method's declared result holds no reference.
	has_name_type  bool
	name_type      Type
	returns_no_ref bool
}

// Before the conflict allow synchronous reads, but keep the loan for any
// possible alias, deferred use or capture. At and after it any mention is live.
fn (tc &TypeChecker) ownership_loan_uses_safe(id flat.NodeId, name string, read bool, inspect_method bool, scan OwnershipLoanScan, depth int, mut budget int) bool {
	if !tc.valid_node_id(id) { return true }
	budget--
	if budget < 0 || depth > 128 { return false }
	node := tc.a.node(id)
	mut allow := read
	match node.kind {
		.goto_stmt, .asm_stmt { return false }
		.ident, .param { return read || node.value != name }
		.expr_stmt, .selector, .paren, .assert_stmt, .block, .if_expr, .match_branch, .match_stmt {}
		.prefix { allow = read && node.op == .mul }
		.for_in_stmt {
			// A `for ... in &container` borrow lasts only for the loop, so reading the
			// container in the header cannot extend a loan past the loop, as long as
			// the body lets none of the loop bindings escape. The body runs again on
			// the next iteration, so it is otherwise scanned as no longer read.
			if read && node.children_count > 0 {
				first := int_min(node.value.int(), node.children_count)
				mut bindings := []string{}
				for i in 0 .. first {
					mut child_id := tc.a.child(node, i)
					if i == 2 {
						expr := tc.a.node(child_id)
						if expr.kind == .prefix && expr.op == .amp && expr.children_count == 1 {
							child_id = tc.a.child(expr, 0)
						}
					} else {
						binding := tc.a.node(child_id)
						if binding.kind == .ident && binding.value.len > 0 && binding.value != '_' {
							bindings << binding.value
						}
					}
					if !tc.ownership_loan_uses_safe(child_id, name, true, inspect_method, scan, depth + 1, mut budget) {
						return false
					}
				}
				for i in first .. node.children_count {
					stmt := tc.a.child(node, i)
					for binding in bindings {
						if !tc.ownership_loan_uses_safe(stmt, binding, true, false, scan, depth + 1, mut budget) {
							return false
						}
					}
					if !tc.ownership_loan_uses_safe(stmt, name, false, inspect_method, scan, depth + 1, mut budget) {
						return false
					}
				}
				return true
			}
		}
		.infix { allow = read && node.op in [.eq, .ne] }
		.is_expr { allow = read && scan.loan }
		.decl_assign {
			allow = read && scan.loan && node.children_count == 2 && node.value != 'static'
				&& tc.ownership_loan_value_holds_no_reference(tc.a.child(node, 1), name, scan)
		}
		.return_stmt {
			allow = read && scan.loan
			if allow && !scan.returns_no_ref {
				for i in 0 .. node.children_count {
					if !tc.ownership_loan_value_holds_no_reference(tc.a.child(node, i), name, scan) {
						allow = false
						break
					}
				}
			}
		}
		.assign {
			allow = read && node.children_count == 2 && tc.ownership_expr_names_local(tc.a.child(node, 0), '_')
		}
		.call {
			allow = false
			if read && node.children_count > 0 {
				callee := tc.a.child_node(node, 0)
				if scan.loan && callee.kind == .selector && callee.children_count == 1
					&& tc.ownership_loan_method_call_reads(id, name, scan, depth, mut budget) {
					return true
				}
				if callee.kind == .ident && callee.value in ['print', 'println', 'eprint', 'eprintln']
					&& tc.ownership_call_is_builtin(id, callee.value) {
					allow = true
				} else if inspect_method && callee.kind == .selector && node.children_count == 1
					&& callee.children_count == 1 && tc.ownership_expr_names_local(tc.a.child(callee, 0), name) {
					// Check a local method's receiver uses once. Opaque and recursive
					// calls may retain the reference even if the result is ignored.
					method := tc.resolved_call_name(id) or { return false }
					decl := tc.visible_mutation_fn_decl(method, tc.cur_module) or { return false }
					receiver := tc.visible_mutation_fn_param(decl, 0) or { return false }
					body := tc.a.node(flat.NodeId(decl.idx))
					if receiver.is_mut || body.is_mut || body.kind != .fn_decl { return false }
					for i in 1 .. body.children_count {
						if !tc.ownership_loan_uses_safe(tc.a.child(body, i), receiver.value, true, false, scan, depth + 1, mut budget) {
							return false
						}
					}
					return true
				}
			}
		}
		else { allow = false }
	}
	for i in 0 .. node.children_count {
		if !tc.ownership_loan_uses_safe(tc.a.child(node, i), name, allow, inspect_method, scan, depth + 1, mut budget) {
			return false
		}
	}
	return true
}

// ownership_loan_method_call_reads reports whether the method call `id` only reads
// through `name`. An argument that mentions `name` must hold no reference and must not
// be `mut`, so the callee cannot keep it. A receiver that may hold a reference must be
// the local itself, passed to an immutable receiver whose method body only reads it
// and returns no reference taken from it. The parent checks the call's own value.
fn (tc &TypeChecker) ownership_loan_method_call_reads(id flat.NodeId, name string, scan OwnershipLoanScan, depth int, mut budget int) bool {
	node := tc.a.node(id)
	callee := tc.a.child_node(node, 0)
	for i in 1 .. node.children_count {
		arg_id := tc.a.child(node, i)
		if !tc.ownership_expr_mentions_name(arg_id, name) {
			continue
		}
		if tc.a.node(arg_id).is_mut || !tc.ownership_loan_value_holds_no_reference(arg_id, name, scan)
			|| !tc.ownership_loan_uses_safe(arg_id, name, true, false, scan, depth + 1, mut budget) {
			return false
		}
	}
	receiver_id := tc.a.child(callee, 0)
	if !tc.ownership_expr_mentions_name(receiver_id, name) {
		return true
	}
	if tc.ownership_loan_value_holds_no_reference(receiver_id, name, scan) {
		return tc.ownership_loan_uses_safe(receiver_id, name, true, false, scan, depth + 1, mut budget)
	}
	if !tc.ownership_expr_names_local(receiver_id, name) || depth > 32 {
		return false
	}
	method := tc.resolved_call_name(id) or { return false }
	decl := tc.visible_mutation_fn_decl(method, tc.cur_module) or { return false }
	receiver := tc.visible_mutation_fn_param(decl, 0) or { return false }
	body := tc.a.node(flat.NodeId(decl.idx))
	params := tc.fn_param_types[method] or { return false }
	if receiver.is_mut || body.is_mut || body.kind != .fn_decl
		|| params.len == 0 {
		return false
	}
	mut returns_no_ref := false
	if result := tc.fn_ret_types[method] {
		mut seen := map[u32]bool{}
		returns_no_ref = !tc.ownership_type_may_hold_reference(result, mut seen)
	}
	body_scan := OwnershipLoanScan{
		loan:           true
		has_name_type:  true
		name_type:      params[0]
		returns_no_ref: returns_no_ref
	}
	for i in 1 .. body.children_count {
		if !tc.ownership_loan_uses_safe(tc.a.child(body, i), receiver.value, true, false, body_scan, depth + 1, mut budget) {
			return false
		}
	}
	return true
}

// ownership_loan_value_holds_no_reference reports whether the value of expression `id`
// has a type that cannot hold a reference. A literal holds none.
fn (tc &TypeChecker) ownership_loan_value_holds_no_reference(id flat.NodeId, name string, scan OwnershipLoanScan) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind in [.int_literal, .float_literal, .bool_literal, .char_literal, .string_literal] {
		return true
	}
	mut typ := Type(void_)
	if t := tc.expr_type(id) {
		typ = t
	} else if scan.has_name_type {
		typ = tc.ownership_loan_projection_type(id, name, scan.name_type) or { return false }
	} else {
		return false
	}
	mut seen := map[u32]bool{}
	return !tc.ownership_type_may_hold_reference(typ, mut seen)
}

// ownership_loan_projection_type returns the type of a field chain rooted at `name`,
// whose type is `name_type`, reading the fields through references.
fn (tc &TypeChecker) ownership_loan_projection_type(id flat.NodeId, name string, name_type Type) ?Type {
	node := tc.a.node(tc.ownership_unwrap_expr(id))
	if node.kind == .ident && node.value == name {
		return name_type
	}
	if node.kind != .selector || node.children_count != 1 {
		return none
	}
	mut base := unalias_type(tc.ownership_loan_projection_type(tc.a.child(node, 0), name,
		name_type)?)
	if base is Pointer {
		base = unalias_type(*base.base_type)
	}
	if base is Struct {
		field_type := tc.struct_field_type_name(base.source_type_id(), node.value)?
		return *tc.parse_type(field_type)
	}
	if node.value == 'len' && (base is String || base is Array || base is Map) {
		return Type(int_)
	}
	return none
}

// ownership_type_may_hold_reference reports whether a value of `typ` may hold a
// reference: a pointer, or an interface, sum type, function or channel, which can all
// carry one, or a container or struct (including private fields) with one inside.
fn (tc &TypeChecker) ownership_type_may_hold_reference(typ Type, mut seen map[u32]bool) bool {
	clean := unalias_type(typ)
	match clean {
		Void, Primitive, String, Char, Rune, ISize, USize, Nil, None, Enum {
			return false
		}
		Array {
			return tc.ownership_type_may_hold_reference(*clean.elem_type, mut seen)
		}
		ArrayFixed {
			return tc.ownership_type_may_hold_reference(*clean.elem_type, mut seen)
		}
		Map {
			return tc.ownership_type_may_hold_reference(*clean.key_type, mut seen)
				|| tc.ownership_type_may_hold_reference(*clean.value_type, mut seen)
		}
		OptionType {
			return tc.ownership_type_may_hold_reference(*clean.base_type, mut seen)
		}
		ResultType {
			return tc.ownership_type_may_hold_reference(*clean.base_type, mut seen)
		}
		MultiReturn {
			for t in clean.types {
				if tc.ownership_type_may_hold_reference(t, mut seen) {
					return true
				}
			}
			return false
		}
		Struct {
			if seen[clean.name_id] {
				return false
			}
			seen[clean.name_id] = true
			for field in tc.struct_fields_for_init(clean.source_type_id()) {
				if tc.ownership_type_may_hold_reference(field.typ, mut seen) {
					return true
				}
			}
			return false
		}
		else {
			return true
		}
	}
}

fn (mut tc TypeChecker) ownership_storage_participates(name string) bool {
	if name == '' {
		return false
	}
	st := tc.ownership_state()
	if name in st.owned_vars {
		return true
	}
	for owned_name, _ in st.owned_vars {
		if ownership_storage_keys_overlap(name, owned_name) {
			return true
		}
	}
	return false
}

fn ownership_storage_keys_overlap(a string, b string) bool {
	return a == b || ownership_storage_key_is_descendant(a, b)
		|| ownership_storage_key_is_descendant(b, a) || ownership_storage_keys_dynamic_overlap(a, b)
		|| ownership_storage_keys_dynamic_overlap(b, a)
}

fn ownership_storage_key_is_descendant(child string, parent string) bool {
	if child.len <= parent.len || !child.starts_with(parent) {
		return false
	}
	next := child[parent.len]
	return next == `.` || next == `[`
}

// ownership_storage_key_dynamic_projection_of reports whether `pattern` (such as
// `xs[*].a`) names a part of `key` (such as `xs[0]`) for some value of the index.
fn ownership_storage_key_dynamic_projection_of(pattern string, key string) bool {
	marker_idx := pattern.index('[*]') or { return false }
	key_prefix := '${pattern[..marker_idx]}['
	if !key.starts_with(key_prefix) {
		return false
	}
	key_rest := key[key_prefix.len..]
	key_close_idx := key_rest.index(']') or { return false }
	key_after := key_rest[key_close_idx + 1..]
	pattern_after := pattern[marker_idx + 3..]
	if key_after.contains('[*]') || pattern_after.len <= key_after.len
		|| !pattern_after.starts_with(key_after) {
		return false
	}
	next := pattern_after[key_after.len]
	return next == `.` || next == `[`
}

fn ownership_storage_key_has_dynamic_index(name string) bool {
	return name.contains('[*]')
}

fn ownership_storage_keys_dynamic_overlap(pattern string, key string) bool {
	marker_idx := pattern.index('[*]') or { return false }
	prefix := pattern[..marker_idx]
	key_prefix := '${prefix}['
	if !key.starts_with(key_prefix) {
		return false
	}
	key_rest := key[key_prefix.len..]
	key_close_idx := key_rest.index(']') or { return false }
	pattern_after := pattern[marker_idx + 3..]
	key_after := key_rest[key_close_idx + 1..]
	if pattern_after.len == 0 || key_after.len == 0 {
		return true
	}
	return ownership_storage_keys_overlap(pattern_after, key_after)
}

fn (mut tc TypeChecker) ownership_add_borrow(var_name string, borrower string, pos flat.NodeId, is_mut bool) {
	if conflict := tc.ownership_overlapping_borrow_conflict(var_name, is_mut) {
		if is_mut {
			msg := if conflict.borrow.is_mut {
				'cannot borrow `${var_name}` as mutable because `${conflict.name}` is already borrowed as mutable'
			} else {
				'cannot borrow `${var_name}` as mutable because `${conflict.name}` is borrowed as immutable'
			}
			tc.record_error(.assignment_mismatch, '${msg}; previous borrow by `${conflict.borrow.borrower}`', pos)
			return
		}
		tc.record_error(.assignment_mismatch, 'cannot borrow `${var_name}` as immutable because `${conflict.name}` is borrowed as mutable by `${conflict.borrow.borrower}`', pos)
		return
	}
	mut st := tc.ownership_state()
	if existing := st.borrowed_vars[var_name] {
		if is_mut && existing.len > 0 {
			borrow := existing[0]
			msg := if borrow.is_mut {
				'cannot borrow `${var_name}` as mutable more than once'
			} else {
				'cannot borrow `${var_name}` as mutable because it is also borrowed as immutable'
			}
			tc.record_error(.assignment_mismatch, '${msg}; previous borrow by `${borrow.borrower}`', pos)
			return
		}
		if !is_mut {
			for borrow in existing {
				if borrow.is_mut {
					tc.record_error(.assignment_mismatch, 'cannot borrow `${var_name}` as immutable because it is borrowed as mutable by `${borrow.borrower}`', pos)
					return
				}
			}
		}
		mut updated := existing.clone()
		updated << BorrowInfo{
			borrower: borrower
			pos:      pos
			is_mut:   is_mut
		}
		st.borrowed_vars[var_name] = updated
		return
	}
	st.borrowed_vars[var_name] = [
		BorrowInfo{
			borrower: borrower
			pos:      pos
			is_mut:   is_mut
		},
	]
}

fn (mut tc TypeChecker) ownership_overlapping_borrow_conflict(var_name string, is_mut bool) ?OwnershipBorrowConflict {
	st := tc.ownership_state()
	for borrowed_name, borrows in st.borrowed_vars {
		if borrowed_name == var_name || borrows.len == 0 {
			continue
		}
		if !ownership_storage_keys_overlap(var_name, borrowed_name) {
			continue
		}
		for borrow in borrows {
			if is_mut || borrow.is_mut {
				return OwnershipBorrowConflict{
					name:   borrowed_name
					borrow: borrow
				}
			}
		}
	}
	return none
}

fn (mut tc TypeChecker) ownership_release_borrow(var_name string, borrower string) {
	mut st := tc.ownership_state()
	existing := st.borrowed_vars[var_name] or { return }
	mut remaining := []BorrowInfo{}
	mut removed := false
	for borrow in existing {
		if !removed && borrow.borrower == borrower {
			removed = true
			continue
		}
		remaining << borrow
	}
	if remaining.len > 0 {
		st.borrowed_vars[var_name] = remaining
	} else {
		st.borrowed_vars.delete(var_name)
	}
}

fn (mut tc TypeChecker) ownership_borrower_snapshot(borrower string) []OwnershipBorrowerSnapshot {
	if borrower == '' {
		return []OwnershipBorrowerSnapshot{}
	}
	st := tc.ownership_state()
	mut out := []OwnershipBorrowerSnapshot{}
	for var_name, borrows in st.borrowed_vars {
		for borrow in borrows {
			if borrow.borrower == borrower
				|| ownership_storage_key_is_descendant(borrow.borrower, borrower) {
				out << OwnershipBorrowerSnapshot{
					var_name: var_name
					borrow:   borrow
				}
			}
		}
	}
	return out
}

fn (mut tc TypeChecker) ownership_release_borrower(borrower string) {
	if borrower == '' {
		return
	}
	mut st := tc.ownership_state()
	mut emptied := []string{}
	for var_name, borrows in st.borrowed_vars {
		mut remaining := []BorrowInfo{}
		for borrow in borrows {
			if borrow.borrower != borrower
				&& !ownership_storage_key_is_descendant(borrow.borrower, borrower) {
				remaining << borrow
			}
		}
		if remaining.len > 0 {
			st.borrowed_vars[var_name] = remaining
		} else {
			emptied << var_name
		}
	}
	for var_name in emptied {
		st.borrowed_vars.delete(var_name)
	}
}

fn (mut tc TypeChecker) ownership_reject_global_move(name string, pos flat.NodeId, target string, is_call bool) {
	if !tc.ownership_sum_name_has_owner(name) {
		if source := tc.ownership_borrowed_alias_source(name, false) {
			action := if is_call { 'move into function' } else { 'move to' }
			tc.record_error(.assignment_mismatch, 'cannot move `${name}` because it borrows `${source}`; attempted ${action} `${target}`', pos)
		}
	}
	if tname_source_id := tc.ownership_owned_global_type_name(name) {
		tname := flat.source_type_name(tname_source_id)

		action := if is_call { 'move into function' } else { 'move to' }
		tc.record_error(.assignment_mismatch, 'cannot move owned global `${name}` of type `${tname}`; attempted ${action} `${target}`', pos)
	}
}

fn (mut tc TypeChecker) ownership_borrowed_alias_source(name string, mutable_only bool) ?string {
	if name == '' {
		return none
	}
	st := tc.ownership_state()
	for source, borrows in st.borrowed_vars {
		for borrow in borrows {
			if mutable_only && !borrow.is_mut {
				continue
			}
			if borrow.borrower == name {
				return source
			}
			if ownership_storage_key_is_descendant(name, borrow.borrower) {
				return source + name[borrow.borrower.len..]
			}
		}
	}
	return none
}

fn (mut tc TypeChecker) ownership_owned_global_type_name(name string) ?u32 {
	st := tc.ownership_state()
	if tname := st.owned_globals.type_id(name) {
		return tname
	}
	for global_name, tname_id in st.owned_globals.ids {
		if ownership_storage_key_is_descendant(global_name, name) {
			return tname_id
		}
	}
	qname := ownership_qualify_storage_key(tc.cur_module, name)
	if qname != name {
		if tname := st.owned_globals.type_id(qname) {
			return tname
		}
		for global_name, tname_id in st.owned_globals.ids {
			if ownership_storage_key_is_descendant(global_name, qname) {
				return tname_id
			}
		}
	}
	return none
}

fn ownership_generic_base_type_name(name_id u32) u32 {
	shape := flat.source_type_shape(name_id)
	if !shape.has(.bracketed) || shape.has(.leading_bracket) {
		return name_id
	}
	return flat.source_type_syntax(name_id).generic_base()
}

fn ownership_marker_name_candidates(name_id u32) []u32 {
	base_id := ownership_generic_base_type_name(name_id)
	mut out := [name_id]
	if base_id != name_id { out << base_id }
	return out
}

fn (tc &TypeChecker) ownership_type_is_owned(typ Type) bool {
	if typ is Pointer || typ is Void || typ is Unknown {
		return false
	}
	if typ is Alias {
		return tc.ownership_type_is_owned(typ.base_type)
	}
	if typ is OptionType {
		// An optional whose payload is a Copy (non-owned) type is itself Copy,
		// mirroring Rust (`Option<char>`/`Option<i32>` are Copy). Only optionals
		// of owned payloads (e.g. `?string`, `?[]u8`) require move tracking.
		return tc.ownership_type_is_owned(typ.base_type)
	}
	if typ is ResultType {
		return true
	}
	if typ is Struct {
		name_id := typ.source_type_id()
		base_id := ownership_generic_base_type_name(name_id)
		if name_id in tc.ownership.copy_structs
			|| (base_id != name_id && base_id in tc.ownership.copy_structs) {
			return false
		}
		if name_id in tc.ownership.owned_structs
			|| (base_id != name_id && base_id in tc.ownership.owned_structs) {
			return true
		}
		mut seen := map[u32]bool{}
		return tc.ownership_type_requires_destruction_inner(typ, 0, mut seen)
			|| tc.ownership_type_name_has_drop(name_id)
	}
	return false
}

fn (tc &TypeChecker) ownership_type_is_string(typ Type) bool {
	clean := unwrap_pointer(typ)
	if clean is String {
		return true
	}
	if clean is Alias {
		return tc.ownership_type_is_string(clean.base_type)
	}
	return false
}

// ownership_drop_entries_at_return returns the destructor snapshot recorded
// after the return value has been moved out of the current function.
pub fn (tc &TypeChecker) ownership_drop_entries_at_return(fn_name string, source_file string, index int) []OwnershipDropEntry {
	if tc.ownership == unsafe { nil } {
		return []OwnershipDropEntry{}
	}
	return (tc.ownership.drop_at_returns['${tc.fn_ownership_names[fn_name] or { fn_name }}\x01${source_file}\x01${index}'] or { []OwnershipDropEntry{} }).clone()
}

// ownership_has_return_node reports whether the checker recorded a drop list for this
// return node. An empty list is still a recorded answer.
pub fn (tc &TypeChecker) ownership_has_return_node(fn_name string, source_file string, id flat.NodeId) bool {
	if tc.ownership == unsafe { nil } {
		return false
	}
	return '${tc.fn_ownership_names[fn_name] or { fn_name }}\x01${source_file}\x01${int(id)}' in tc.ownership.drop_at_return_nodes
}

// ownership_drop_entries_at_return_node returns the destructor snapshot recorded
// for the original return node, used by transformer-expanded return paths.
pub fn (tc &TypeChecker) ownership_drop_entries_at_return_node(fn_name string, source_file string, id flat.NodeId) []OwnershipDropEntry {
	if tc.ownership == unsafe { nil } {
		return []OwnershipDropEntry{}
	}
	return (tc.ownership.drop_at_return_nodes['${tc.fn_ownership_names[fn_name] or { fn_name }}\x01${source_file}\x01${int(id)}'] or {
		[]OwnershipDropEntry{}
	}).clone()
}

// ownership_drop_entries_at_propagation returns the destructor snapshot recorded at a propagation site.
pub fn (tc &TypeChecker) ownership_drop_entries_at_propagation(fn_name string, source_file string, index int) []OwnershipDropEntry {
	if tc.ownership == unsafe { nil } {
		return []OwnershipDropEntry{}
	}
	return (tc.ownership.drop_at_propagations['${tc.fn_ownership_names[fn_name] or { fn_name }}\x01${source_file}\x01${index}'] or {
		[]OwnershipDropEntry{}
	}).clone()
}

// ownership_drop_entries_at_loop_control returns the destructor snapshot recorded for a loop-control transfer.
pub fn (tc &TypeChecker) ownership_drop_entries_at_loop_control(fn_name string, source_file string, index int) []OwnershipDropEntry {
	if tc.ownership == unsafe { nil } {
		return []OwnershipDropEntry{}
	}
	return (tc.ownership.drop_at_loop_controls['${tc.fn_ownership_names[fn_name] or { fn_name }}\x01${source_file}\x01${index}'] or {
		[]OwnershipDropEntry{}
	}).clone()
}

// ownership_drop_entries_at_loop_iteration returns the destructor snapshot recorded at a loop-iteration boundary.
pub fn (tc &TypeChecker) ownership_drop_entries_at_loop_iteration(fn_name string, source_file string, index int) []OwnershipDropEntry {
	if tc.ownership == unsafe { nil } {
		return []OwnershipDropEntry{}
	}
	return (tc.ownership.drop_at_loop_iterations['${tc.fn_ownership_names[fn_name] or { fn_name }}\x01${source_file}\x01${index}'] or {
		[]OwnershipDropEntry{}
	}).clone()
}

// ownership_drop_entries_at_scope_exit returns destructors for locals declared
// in one lexical block and still owned at its normal exit.
// records_scope_drops reports whether the checker records destructor slots for lexical
// scopes, which the C backend consumes in order for each block it emits.
pub fn (tc &TypeChecker) records_scope_drops() bool {
	return tc.ownership != unsafe { nil }
}

// ownership_scope_slot_mark returns how many scope-drop slots the current function has
// recorded so far, so a caller can measure the slots one construct records.
fn (mut tc TypeChecker) ownership_scope_slot_mark() int {
	if tc.ownership == unsafe { nil } {
		return 0
	}
	st := tc.ownership_state()
	return st.drop_scope_counts[st.cur_fn] or { 0 }
}

// ownership_record_or_body_scope_slots stores how many scope-drop slots the checker
// recorded while checking the `or` body `body_id`, counted from `mark`.
fn (mut tc TypeChecker) ownership_record_or_body_scope_slots(body_id flat.NodeId, mark int) {
	if tc.ownership == unsafe { nil } {
		return
	}
	mut st := tc.ownership_state()
	slots := (st.drop_scope_counts[st.cur_fn] or { 0 }) - mark
	st.own_drop_records()
	st.or_body_scope_slots[int(body_id)] = slots
}

// ownership_or_body_scope_slots returns how many scope-drop slots the checker recorded
// for the `or` body `body_id`, including its own scope, or -1 when it recorded none
// for that node. The transformer and codegen consume them when they elide that body.
pub fn (tc &TypeChecker) ownership_or_body_scope_slots(body_id flat.NodeId) int {
	if tc.ownership == unsafe { nil } {
		return -1
	}
	return tc.ownership.or_body_scope_slots[int(body_id)] or { -1 }
}

pub fn (tc &TypeChecker) ownership_drop_entries_at_scope_exit(fn_name string, source_file string, index int) []OwnershipDropEntry {
	if tc.ownership == unsafe { nil } {
		return []OwnershipDropEntry{}
	}
	return (tc.ownership.drop_at_scope_exit['${tc.fn_ownership_names[fn_name] or { fn_name }}\x01${source_file}\x01${index}'] or { []OwnershipDropEntry{} }).clone()
}

// ownership_drop_entries_at_fn_exit returns destructors for parameters and
// function-scope locals still owned at the implicit function exit.
pub fn (tc &TypeChecker) ownership_drop_entries_at_fn_exit(fn_name string, source_file string) []OwnershipDropEntry {
	if tc.ownership == unsafe { nil } {
		return []OwnershipDropEntry{}
	}
	return (tc.ownership.drop_at_fn_exit['${tc.fn_ownership_names[fn_name] or { fn_name }}\x01${source_file}'] or { []OwnershipDropEntry{} }).clone()
}

// ownership_drop_type_names returns source spelling IDs for concrete receiver types whose Drop
// methods are referenced by compiler-generated destructor calls.
pub fn (tc &TypeChecker) ownership_drop_type_names() []u32 {
	if tc.ownership == unsafe { nil } {
		return []u32{}
	}
	mut names := tc.ownership.drop_type_names.keys()
	names.sort_with_compare(compare_ownership_drop_type_names)
	return names
}

fn compare_ownership_drop_type_names(a &u32, b &u32) int {
	return compare_strings(flat.source_type_name(*a), flat.source_type_name(*b))
}

fn ownership_group_drop_value_type_names(sites map[string][]OwnershipDropEntry, mut per_fn map[string]map[u32]bool) {
	for key, entries in sites {
		fn_name := ownership_drop_key_fn(key)
		for entry in entries {
			per_fn[fn_name][entry.type_name] = true
		}
	}
}

// ownership_drop_value_type_names_by_fn groups source spelling IDs from cleanup sites under
// the function referencing them, so a caller can skip the destructors only dead fns needed.
pub fn (tc &TypeChecker) ownership_drop_value_type_names_by_fn() map[string][]u32 {
	mut result := map[string][]u32{}
	if tc.ownership == unsafe { nil } {
		return result
	}
	mut per_fn := map[string]map[u32]bool{}
	ownership_group_drop_value_type_names(tc.ownership.drop_at_fn_exit, mut per_fn)
	ownership_group_drop_value_type_names(tc.ownership.drop_at_returns, mut per_fn)
	ownership_group_drop_value_type_names(tc.ownership.drop_at_return_nodes, mut per_fn)
	ownership_group_drop_value_type_names(tc.ownership.drop_at_propagations, mut per_fn)
	ownership_group_drop_value_type_names(tc.ownership.drop_at_loop_controls, mut per_fn)
	ownership_group_drop_value_type_names(tc.ownership.drop_at_loop_iterations, mut per_fn)
	ownership_group_drop_value_type_names(tc.ownership.drop_at_scope_exit, mut per_fn)
	for fn_name, names in per_fn {
		result[fn_name] = names.keys()
	}
	return result
}

fn ownership_drop_key_fn(key string) string {
	return key.all_before('\x01')
}

// inherit_ownership_codegen_metadata_from shares the immutable ownership
// snapshots with a parallel code-generation checker fork.
pub fn (mut tc TypeChecker) inherit_ownership_codegen_metadata_from(src &TypeChecker) {
	if src.ownership == unsafe { nil } {
		tc.ownership = unsafe { nil }
		return
	}
	mut cloned := *src.ownership
	cloned.scope_frames = []OwnershipScopeFrame{}
	cloned.frames = []OwnershipFrame{}
	cloned.branch_groups = []OwnershipBranchGroup{}
	cloned.pending_value_branch_groups = []OwnershipBranchGroup{}
	cloned.pointer_index_aliases = map[string]string{}
	cloned.suppressed_checks++
	tc.ownership = &cloned
}

fn (tc &TypeChecker) match_covers_all_variants(node flat.Node) bool {
	return tc.match_covers_all_enum_variants(node)
		|| tc.ownership_match_covers_all_sum_variants(node)
}

fn (tc &TypeChecker) ownership_match_covers_all_sum_variants(node flat.Node) bool {
	if node.children_count < 2 {
		return false
	}
	subject_type := unwrap_pointer(tc.resolve_type(tc.a.child(&node, 0)))
	mut sum_name := u32(0)
	if subject_type is SumType {
		sum_name = subject_type.source_type_id()
	} else {
		return false
	}
	variants := tc.sum_types.type_ids(sum_name) or { return false }
	if variants.len == 0 {
		return false
	}
	mut covered := map[u32]bool{}
	for i in 1 .. node.children_count {
		branch := tc.a.child_node(&node, i)
		if branch.kind != .match_branch {
			return false
		}
		if branch.value == 'else' {
			return true
		}
		n_conds := branch.value.int()
		for j in 0 .. n_conds {
			cond := tc.a.child_node(branch, j)
			pattern_id := tc.match_type_pattern(cond) or { continue }
			pattern_short := flat.source_type_syntax(pattern_id).unqualified()
			qpattern_id := tc.qualify_type_name(pattern_id)
			for variant_id in variants {
				if variant_id == pattern_id || variant_id == qpattern_id
					|| flat.source_type_syntax(variant_id).unqualified() == pattern_short {
					covered[variant_id] = true
				}
			}
		}
	}
	for variant_id in variants {
		if variant_id !in covered {
			return false
		}
	}
	return true
}

fn (mut tc TypeChecker) ownership_type_for_var(name string, fallback Type) Type {
	tname := tc.ownership_state().owned_var_types.type_id(name) or { return fallback }
	if tname == flat.source_type_string {
		return Type(String{})
	}
	return *tc.parse_type(tname)
}

fn (mut tc TypeChecker) ownership_type_for_name(name string, fallback Type) Type {
	return tc.ownership_type_for_var(name, fallback)
}

fn (tc &TypeChecker) ownership_method_keeps_receiver(method_name string) bool {
	short_method := method_name.all_after_last('.')
	if short_method in ['clone', 'to_owned', 'str'] {
		return true
	}
	return false
}

fn (tc &TypeChecker) ownership_array_builtin_keeps_receiver(recv_id flat.NodeId, method_name string) bool {
	if unalias_type(unwrap_pointer(tc.resolve_type(recv_id))) !is Array {
		return false
	}
	return tc.ownership_fn_declared_in_builtin('array.${method_name}')
}

fn (tc &TypeChecker) ownership_map_builtin_keeps_receiver(recv_id flat.NodeId, method_name string) bool {
	if unalias_type(unwrap_pointer(tc.resolve_type(recv_id))) !is Map {
		return false
	}
	return tc.ownership_fn_declared_in_builtin('map.${method_name}')
}

// ownership_string_builtin_keeps_receiver reports whether a method call whose receiver is a
// builtin `string` should borrow rather than move the receiver. Builtin string methods
// (`contains`, `starts_with`, `split`, `to_upper`, ...) only read the receiver; none consume
// the string's heap buffer, so a `string` receiver passed by value borrows just like Rust's
// `&self` string methods. User-defined by-value string methods still move the receiver.
fn (tc &TypeChecker) ownership_string_builtin_keeps_receiver(recv_id flat.NodeId, method_name string) bool {
	if unwrap_pointer(tc.resolve_type(recv_id)) !is String {
		return false
	}
	return tc.ownership_fn_declared_in_builtin('string.${method_name}')
}

fn (tc &TypeChecker) ownership_fn_declared_in_builtin(fn_name string) bool {
	return tc.ownership_fn_declared_in_stdlib_module(fn_name, 'builtin')
}

fn (tc &TypeChecker) ownership_fn_declared_in_stdlib_module(fn_name string, module_path string) bool {
	file := tc.fn_type_files[fn_name] or { return false }
	// The header name can omit the parent modules. Use the source recorded
	// when the driver loaded the declaration.
	source := tc.a.cached_header_sources[file] or { file }
	normalized := source.replace('\\', '/')
	return normalized.starts_with('vlib/${module_path}/')
		|| normalized.contains('/vlib/${module_path}/')
}

fn (tc &TypeChecker) ownership_builtin_string_arg_escapes(fn_name string, param_idx int, typ Type) bool {
	return param_idx > 0 && unalias_type(typ) is String && fn_name.starts_with('string.')
		&& tc.ownership_fn_declared_in_builtin(fn_name)
		&& tc.ownership_call_returns_param(fn_name, param_idx)
}

// Printing only formats its arguments; it never keeps their storage.
fn (tc &TypeChecker) ownership_print_arg_is_borrowed(fn_name string) bool {
	if fn_name !in ['print', 'println', 'eprint', 'eprintln', 'builtin.print', 'builtin.println',
		'builtin.eprint', 'builtin.eprintln'] {
		return false
	}
	return tc.ownership_fn_declared_in_builtin(fn_name.all_after_last('.'))
}

// The pure `arrays` helpers read their source collections and build new results.
fn (tc &TypeChecker) ownership_arrays_arg_is_borrowed(fn_name string, param_idx int) bool {
	if !tc.ownership_fn_declared_in_stdlib_module(fn_name, 'arrays') {
		return false
	}
	method := fn_name.all_after_last('.').all_before('[')
	if method in ['uniq', 'uniq_only', 'uniq_only_repeated', 'uniq_all_repeated', 'flatten'] {
		return param_idx == 0
	}
	if method in ['merge', 'merge_desc'] || method == 'binary_search' {
		return param_idx in [0, 1]
	}
	return false
}

// Read-only datatypes container queries inspect their query values without taking ownership.
fn (tc &TypeChecker) ownership_datatypes_arg_is_borrowed(fn_name string, param_idx int) bool {
	if param_idx <= 0 || !tc.ownership_fn_declared_in_stdlib_module(fn_name, 'datatypes') {
		return false
	}
	method := fn_name.all_after_last('.')
	if method in ['range_keys', 'iterate', 'range'] {
		return param_idx in [1, 2]
	}
	return param_idx == 1 && method in ['exists', 'lookup', 'contains', 'successors', 'to_left',
		'to_right', 'get', 'values', 'index']
}

// Standard serializers and hash sums read their inputs without taking ownership.
fn (tc &TypeChecker) ownership_standard_arg_is_borrowed(fn_name string, param_idx int, typ Type) bool {
	if tc.ownership_datatypes_arg_is_borrowed(fn_name, param_idx) {
		return true
	}
	if tc.ownership_print_arg_is_borrowed(fn_name) {
		return true
	}
	if tc.ownership_arrays_arg_is_borrowed(fn_name, param_idx) {
		return true
	}
	if fn_name == 'yaml.encode' && param_idx == 0
		&& tc.ownership_fn_declared_in_stdlib_module(fn_name, 'yaml') {
		return true
	}
	if fn_name == 'json2.encode' && param_idx == 0
		&& tc.ownership_fn_declared_in_stdlib_module(fn_name, 'json2') {
		return true
	}
	if fn_name == 'toml.encode' && param_idx == 0
		&& tc.ownership_fn_declared_in_stdlib_module(fn_name, 'toml') {
		return true
	}
	arg_type := unalias_type(typ)
	if param_idx == 0 && ((fn_name == 'hex.encode' && arg_type is Array)
		|| (fn_name == 'hex.decode' && arg_type is String)) {
		return tc.ownership_fn_declared_in_stdlib_module(fn_name, 'encoding/hex')
	}
	if param_idx == 0 && ((fn_name == 'base64.encode' && arg_type is Array)
		|| (fn_name == 'base64.decode' && arg_type is String)) {
		return tc.ownership_fn_declared_in_stdlib_module(fn_name, 'encoding/base64')
	}
	if fn_name == 'csv.Writer.write' && param_idx == 1 && arg_type is Array {
		return tc.ownership_fn_declared_in_stdlib_module(fn_name, 'encoding/csv')
	}
	if fn_name == 'os.exec' && param_idx == 0 && arg_type is Array {
		return tc.ownership_fn_declared_in_stdlib_module(fn_name, 'os')
	}
	if arg_type is Array && is_byte_type(arg_type.elem_type) {
		// Compression backends only read the bytes they compress or decompress.
		if param_idx == 0 && tc.ownership_fn_declared_in_stdlib_module(fn_name, 'compress') {
			return true
		}
		if param_idx == 0 && fn_name in [
			'binary.big_endian_u16',
			'binary.big_endian_u16_at',
			'binary.big_endian_u16_end',
			'binary.big_endian_u32',
			'binary.big_endian_u32_at',
			'binary.big_endian_u32_end',
			'binary.big_endian_u64',
			'binary.big_endian_u64_at',
			'binary.big_endian_u64_end',
			'binary.little_endian_u16',
			'binary.little_endian_u16_at',
			'binary.little_endian_u16_end',
			'binary.little_endian_u32',
			'binary.little_endian_u32_at',
			'binary.little_endian_u32_end',
			'binary.little_endian_u64',
			'binary.little_endian_u64_at',
			'binary.little_endian_u64_end',
			'binary.big_endian_f32_at',
			'binary.big_endian_f64_at',
			'binary.little_endian_f32_at',
			'binary.little_endian_f64_at',
		] {
			return tc.ownership_fn_declared_in_stdlib_module(fn_name, 'encoding/binary')
		}
		module_path := match fn_name {
			'md5.sum' { 'crypto/md5' }
			'sha1.sum' { 'crypto/sha1' }
			'sha256.sum', 'sha256.sum224', 'sha256.sum256' { 'crypto/sha256' }
			'sha512.sum384', 'sha512.sum512', 'sha512.sum512_224', 'sha512.sum512_256' {
				'crypto/sha512'
			}
			'sha3.sum224', 'sha3.sum256', 'sha3.sum384', 'sha3.sum512' { 'crypto/sha3' }
			'blake2b.sum160', 'blake2b.sum256', 'blake2b.sum384', 'blake2b.sum512' {
				'crypto/blake2b'
			}
			'blake2s.sum128', 'blake2s.sum160', 'blake2s.sum224', 'blake2s.sum256' {
				'crypto/blake2s'
			}
			'blake3.sum256', 'blake3.sum_keyed256', 'blake3.sum_derive_key256' { 'crypto/blake3' }
			'hash.sum64' { 'hash' }
			'adler32.sum', 'adler32.checksum' { 'hash/adler32' }
			'crc32.sum', 'crc32.sum_with_poly', 'crc32.sum_crc32c', 'crc32.sum_crc32k',
			'crc32.sum_crc32q' {
				'hash/crc32'
			}
			'crc64.sum', 'crc64.sum_with_poly' { 'hash/crc64' }
			'fnv.sum32', 'fnv.sum64', 'fnv.sum32a', 'fnv.sum64a' { 'hash/fnv' }
			'fnv1a.sum32', 'fnv1a.sum64' { 'hash/fnv1a' }
			else { '' }
		}
		return module_path != '' && tc.ownership_fn_declared_in_stdlib_module(fn_name, module_path)
	}
	return arg_type is String && tc.ownership_standard_string_arg_is_borrowed(fn_name, param_idx)
}

// These standard-library APIs inspect or copy string contents without taking their buffers.
// Keep their existing value-shaped signatures compatible with ownership callers. User
// functions and ownership-aware aggregate arguments retain their normal move semantics.
fn (tc &TypeChecker) ownership_standard_string_arg_is_borrowed(fn_name string, param_idx int) bool {
	if fn_name.starts_with('string.') && tc.ownership_fn_declared_in_builtin(fn_name) {
		// Returned arguments transfer their buffers, as in `substr_or`'s fallback.
		// The receiver remains borrowed even when a method returns a view into it.
		return param_idx == 0 || !tc.ownership_call_returns_param(fn_name, param_idx)
	}
	mut standard_module := ''
	if fn_name in ['os.is_abs_path', 'os.is_unc_path', 'os.is_drive_rooted', 'os.is_normal_path',
		'os.win_volume_len', 'os.exists', 'os.is_file', 'os.is_dir', 'os.is_executable', 'os.mkdir',
		'os.mkdir_all', 'os.file_ext', 'os.read_file', 'os.read_bytes', 'os.ls', 'os.real_path',
		'os.walk', 'os.kind_of_existing_path', 'os.join_path', 'os.join_path_single',
		'os.find_abs_path_of_executable', 'os.exists_in_system_path', 'os.getenv', 'os.getenv_opt',
		'os.setenv', 'os.unsetenv'] {
		standard_module = 'os'
	} else if fn_name in ['strconv.parse_uint', 'strconv.parse_int', 'strconv.common_parse_uint',
		'strconv.common_parse_uint2', 'strconv.common_parse_int', 'strconv.atoi', 'strconv.atol',
		'strconv.atof64', 'strconv.atof_quick'] {
		standard_module = 'strconv'
	} else if fn_name in ['strings.Builder.write_string', 'strings.Builder.write_string2'] {
		standard_module = 'strings'
	} else if fn_name == 'md5.hexhash' {
		standard_module = 'crypto/md5'
	} else if fn_name == 'sha256.hexhash' {
		standard_module = 'crypto/sha256'
	} else if fn_name in ['html.escape', 'html.unescape'] {
		standard_module = 'encoding/html'
	} else if fn_name in ['time.parse', 'time.parse_duration', 'time.parse_format'] {
		standard_module = 'time'
	} else if fn_name == 'decimal.from_string' {
		standard_module = 'math/decimal'
	} else if fn_name == 'big.integer_from_string' {
		standard_module = 'math/big'
	} else if fn_name == 'csv.new_reader_from_file' && param_idx == 0 {
		standard_module = 'encoding/csv'
	} else if fn_name in ['net.parse_ip', 'net.parse_cidr'] && param_idx == 0 {
		standard_module = 'net'
	} else if fn_name in ['html.parse', 'html.parse_checked'] {
		standard_module = 'net/html'
	} else if (param_idx == 0 && fn_name in ['markdown.to_html', 'markdown.to_plaintext',
		'x.markdown.to_html', 'x.markdown.to_plaintext'])
		|| (param_idx == 1 && fn_name in ['markdown.Markdown.convert',
			'markdown.Markdown.convert_plaintext', 'markdown.Markdown.parse',
			'x.markdown.Markdown.convert', 'x.markdown.Markdown.convert_plaintext',
			'x.markdown.Markdown.parse']) {
		standard_module = 'x/markdown'
	} else if param_idx == 0 && fn_name in ['json2.decode', 'json2.decode_standard',
		'json2.decode_reuse'] {
		standard_module = 'json2'
	} else if fn_name == 'utf8.validate_str' {
		standard_module = 'encoding/utf8'
	} else if fn_name in ['strings.repeat_string', 'strings.cut', 'strings.cut_prefix',
		'strings.cut_suffix', 'strings.cut_last', 'strings.indent', 'strings.pad_left',
		'strings.pad_right', 'strings.levenshtein_distance', 'strings.levenshtein_distance_percentage',
		'strings.dice_coefficient', 'strings.hamming_distance', 'strings.hamming_similarity',
		'strings.jaro_similarity', 'strings.jaro_winkler_similarity', 'strings.find_between_pair_u8',
		'strings.find_between_pair_rune', 'strings.find_between_pair_string'] {
		// An argument that the callee may return transfers ownership instead.
		if !tc.ownership_call_returns_param(fn_name, param_idx) {
			standard_module = 'strings'
		}
	} else if fn_name == 'os.dir' {
		standard_module = 'os'
	} else if fn_name in ['os.mv', 'os.cp']
		|| (param_idx == 0 && fn_name in ['os.write_file', 'os.rm']) {
		standard_module = 'os'
	} else if param_idx == 0 && (fn_name == 'toml.parse_text'
		|| fn_name.starts_with('toml.decode')) {
		standard_module = 'toml'
	} else if param_idx == 0 && fn_name.starts_with('yaml.decode') {
		standard_module = 'yaml'
	} else if fn_name in ['regex.regex_opt', 'regex.RE.matches_string'] {
		standard_module = 'regex'
	} else if param_idx == 0 && fn_name == 'urllib.parse' {
		standard_module = 'net/urllib'
	} else if param_idx == 0 && fn_name == 'http.get' {
		standard_module = 'net/http'
	} else if fn_name in ['term.bold', 'term.dim', 'term.underline', 'term.reset', 'term.black',
		'term.red', 'term.green', 'term.yellow', 'term.blue', 'term.magenta', 'term.cyan', 'term.white',
		'term.format', 'term.format_rgb', 'term.format_esc'] {
		standard_module = 'term'
	} else if param_idx == 0 && (fn_name == 'xml.escape_text' || fn_name == 'xml.unescape_text'
		|| (fn_name.contains('XMLDocument') && fn_name.ends_with('from_string'))) {
		standard_module = 'encoding/xml'
	}
	if standard_module == '' {
		return false
	}
	return tc.ownership_fn_declared_in_stdlib_module(fn_name, standard_module)
}

// type_name_text resolves the indexed source type spelling.
@[inline]
fn (value &MovedVar) type_name_text() string {
	return flat.source_type_name(value.type_name)
}

// type_name_text resolves the indexed source type spelling.
@[inline]
pub fn (value &OwnershipDropEntry) type_name_text() string {
	return flat.source_type_name(value.type_name)
}

fn ownership_merge_type_text_bindings(mut dst flat.TypeTextBindings, src flat.TypeTextBindings) {
	for name, id in src.ids {
		dst.set_id(name, id)
	}
}
