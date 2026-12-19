module transform

import v.flat
import v.types

fn scan_literal_decl_flags_parallel(_ &Transformer, _ int, mut _ []u8, mut _ []u8) bool {
	return false
}

fn scan_top_level_kind_flags_parallel(_ &flat.FlatAst, _ int, mut _ []u8, _ bool) bool {
	return false
}

fn scan_anonymous_struct_init_flags_parallel(_ &flat.FlatAst, _ int, mut _ []u8) bool {
	return false
}

fn (mut _ Transformer) prepare_parallel_monomorph_scan(_ int, _ int) bool {
	return false
}

// free_mono_batch_scratch has no arena to release: this build runs no scoped specialization batches.
fn (mut _ Transformer) free_mono_batch_scratch() {}

fn (mut _ Transformer) run_serial_scoped_monomorphize_specs(_ []PendingGenericFnSpec, mut _ GenericFnSpecBoolMap, mut _ []string) bool {
	return false
}

fn (mut _ Transformer) run_parallel_monomorphize_specs(_ []PendingGenericFnSpec, _ map[u32]GenericStructDecl, _ map[u32]GenericSumDecl, mut _ GenericFnSpecBoolMap, mut _ []string) bool {
	return false
}

// collect_interface_boxed_types_parallel keeps the interface scan serial when
// v3 is built with the internal `v3_no_parallel` define.
fn (mut t Transformer) collect_interface_boxed_types_parallel() bool {
	return false
}

// run_parallel_transform falls back to the serial transform when v3 is built
// with the internal `v3_no_parallel` define.
fn (mut t Transformer) run_parallel_transform(items []FnWorkItem, _ int, _ int) bool {
	t.transform_pure_items_serial(items)
	return false
}

// scan_late_call_names_dispatch falls back to the serial late-name scan when
// v3 is built with the internal `v3_no_parallel` define.
fn (mut t Transformer) scan_late_call_names_dispatch(cands []LateFnCandidate, used &map[string]bool, candidate_names &map[string]bool) []string {
	return t.scan_late_call_names_range(cands, used, candidate_names, t.new_late_scan_gate(candidate_names), 0, cands.len)
}

// promote_scoped_texts_parallel reports that scoped text promotion stays serial in no-parallel builds.
pub fn promote_scoped_texts_parallel(mut _ flat.FlatAst, _ voidptr) bool {
	return false
}

// promote_scoped_checker_node_caches_parallel reports that checker cache promotion stays serial in no-parallel builds.
pub fn promote_scoped_checker_node_caches_parallel(mut _ types.TypeChecker, _ &flat.FlatAst, _ voidptr, _ int) bool {
	return false
}

// scan_scoped_text_flags_parallel reports that scoped text flag scanning stays serial in no-parallel builds.
pub fn scan_scoped_text_flags_parallel(_ &flat.FlatAst, _ voidptr, mut _ []u8) bool {
	return false
}

// scan_scoped_text_flags_parallel_multi reports that scoped text flag scanning
// stays serial in no-parallel builds.
pub fn scan_scoped_text_flags_parallel_multi(_ &flat.FlatAst, _ []voidptr, mut _ []u8) bool {
	return false
}

// nodes_have_text_in_scopes leaves the helper arenas alone in no-parallel builds:
// they are released after code generation.
pub fn nodes_have_text_in_scopes(_ &flat.FlatAst, _ []voidptr) bool {
	return true
}

fn free_worker_scopes_parallel(_ &flat.FlatAst, _ []voidptr) bool {
	return false
}

// prescan_fixed_array_borrow_bodies leaves every borrow-summary body analysis to
// the serial fixed point when v3 is built with the internal `v3_no_parallel` define.
fn (mut _ Transformer) prescan_fixed_array_borrow_bodies(_ []BorrowCandidate, _ []BorrowDeclItem) BorrowPrescan {
	return BorrowPrescan{}
}

// ReceiverSuffixIndexBuild has no helper thread in no-parallel builds.
struct ReceiverSuffixIndexBuild {}

// start_receiver_suffix_index builds the receiver-method suffix index at once
// when v3 is built with the internal `v3_no_parallel` define.
@[unsafe]
fn (mut t Transformer) start_receiver_suffix_index() &ReceiverSuffixIndexBuild {
	t.rebuild_receiver_method_suffix_index()
	return unsafe { nil }
}

// finish_receiver_suffix_index has nothing to install in no-parallel builds.
fn (mut _ Transformer) finish_receiver_suffix_index(_ &ReceiverSuffixIndexBuild) {}

// prepare_with_pre_scans keeps preparation serial when v3 is built with the
// internal `v3_no_parallel` define.
fn (mut t Transformer) prepare_with_pre_scans() {
	t.prepare()
}
