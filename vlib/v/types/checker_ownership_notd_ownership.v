module types

import v.flat

struct OwnershipState {}

// ownership_assoc_guard returns no update guard without ownership checking.
pub fn (tc &TypeChecker) ownership_assoc_guard(_ flat.NodeId) int {
	return 0
}

// ownership_map_fallback_index returns no guard without ownership analysis.
pub fn (tc &TypeChecker) ownership_map_fallback_index(_ flat.NodeId) int {
	return 0
}

// ownership_fn_literal_cleanup_name returns no cleanup identity when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_fn_literal_cleanup_name(_ flat.NodeId, _ string, _ string) string {
	return ''
}

// ownership_closure_shares_string reports no shared strings when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_closure_shares_string(_ flat.NodeId) bool {
	return false
}

pub struct OwnershipDropEntry {
pub:
	assoc_guard      int
	assoc_value      int
	map_fallback     int
	name             string
	type_name        u32
	optional_wrapper bool
	moved_paths      []string
	escaped_paths    []string
}

// type_name_text resolves the indexed type spelling of a cleanup entry.
@[inline]
pub fn (entry &OwnershipDropEntry) type_name_text() string {
	return flat.source_type_name(entry.type_name)
}

// ownership_drop_entries_at_return returns no destructor entries when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_drop_entries_at_return(_ string, _ string, _ int) []OwnershipDropEntry {
	return []OwnershipDropEntry{}
}

// ownership_drop_entries_at_return_node returns no destructor entries when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_drop_entries_at_return_node(_ string, _ string, _ string) []OwnershipDropEntry {
	return []OwnershipDropEntry{}
}

// ownership_drop_entries_at_propagation returns no destructor entries when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_drop_entries_at_propagation(_ string, _ string, _ int) []OwnershipDropEntry {
	return []OwnershipDropEntry{}
}

// ownership_drop_entries_at_loop_control returns no destructor entries when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_drop_entries_at_loop_control(_ string, _ string, _ int) []OwnershipDropEntry {
	return []OwnershipDropEntry{}
}

// ownership_drop_entries_at_loop_iteration returns no destructor entries when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_drop_entries_at_loop_iteration(_ string, _ string, _ int) []OwnershipDropEntry {
	return []OwnershipDropEntry{}
}

// ownership_drop_entries_at_scope_exit returns no destructor entries when ownership checking is disabled.
// records_scope_drops reports no scope destructor slots when ownership checking is disabled.
pub fn (tc &TypeChecker) records_scope_drops() bool {
	return false
}

// ownership_or_body_scope_slots reports no scope-drop slots when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_or_body_scope_slots(_ flat.NodeId) int {
	return -1
}

pub fn (tc &TypeChecker) ownership_drop_entries_at_scope_exit(_ string, _ string, _ int) []OwnershipDropEntry {
	return []OwnershipDropEntry{}
}

// ownership_drop_entries_at_fn_exit returns no destructor entries when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_drop_entries_at_fn_exit(_ string, _ string) []OwnershipDropEntry {
	return []OwnershipDropEntry{}
}

// ownership_fn_keeps_value_semantics reports no library bodies when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_fn_keeps_value_semantics(_ flat.Node) bool {
	return false
}

// ownership_drop_type_names returns no drop receiver source IDs when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_drop_type_names() []u32 {
	return []u32{}
}

// ownership_drop_value_type_names_by_fn returns no per-function drop source IDs when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_drop_value_type_names_by_fn() map[string][]u32 {
	return map[string][]u32{}
}

// ownership_has_return_node reports no recorded return-node cleanup when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_has_return_node(_ string, _ string, _ flat.NodeId) bool {
	return false
}

// ownership_type_requires_drop reports that no type requires ownership drop handling when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_type_requires_drop(_ Type) bool {
	return false
}

// ownership_ierror_clone_fields returns no field clones without ownership checking.
pub fn (tc &TypeChecker) ownership_ierror_clone_fields(_ Type) ?[]string {
	return none
}

// ownership_type_requires_destruction reports that no type requires ownership destruction when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_type_requires_destruction(_ Type) bool {
	return false
}

// ownership_multi_return_slot_is_owned reports no owned slots without ownership checking.
pub fn (tc &TypeChecker) ownership_multi_return_slot_is_owned(_ flat.NodeId, _ int) bool {
	return false
}

// ownership_multi_return_slot_needs_clone reports no copies without ownership checking.
pub fn (tc &TypeChecker) ownership_multi_return_slot_needs_clone(_ flat.NodeId, _ int) bool {
	return false
}

// ownership_expr_moves_storage reports no storage moves when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_expr_moves_storage(_ flat.NodeId, _ flat.NodeId) bool {
	return false
}

// ownership_swap_moves_values reports no moved swaps when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_swap_moves_values(_ flat.NodeId) bool {
	return false
}

// ownership_expr_creates_owned_value reports no owned-value creation when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_expr_creates_owned_value(_ flat.NodeId) bool {
	return false
}

// ownership_string_interp_allocates reports no allocating interpolations without ownership checking.
pub fn (tc &TypeChecker) ownership_string_interp_allocates(_ flat.NodeId) bool {
	return false
}

// ownership_fn_returns_fresh_owned reports no fresh owned returns without ownership checking.
pub fn (tc &TypeChecker) ownership_fn_returns_fresh_owned(_ string) bool {
	return false
}

// ownership_builtin_returns_fresh_string reports no fresh builtin results without ownership checking.
pub fn (tc &TypeChecker) ownership_builtin_returns_fresh_string(_ string) bool {
	return false
}

// ownership_error_method_returns_copy reports no copies without ownership checking.
pub fn (tc &TypeChecker) ownership_error_method_returns_copy(_ string) bool {
	return false
}

// ownership_fn_returns_fresh_string reports no fresh string returns without ownership checking.
pub fn (tc &TypeChecker) ownership_fn_returns_fresh_string(_ string) bool {
	return false
}

// ownership_interface_method_returns_new_value requires ownership analysis.
pub fn (tc &TypeChecker) ownership_interface_method_returns_new_value(_ string) bool {
	return false
}

// ownership_unwrapped_fresh_string requires ownership analysis.
pub fn (tc &TypeChecker) ownership_unwrapped_fresh_string(_ flat.NodeId) bool {
	return false
}

// ownership_assoc_base_moves_value reports no consumed struct-update bases without ownership checking.
pub fn (tc &TypeChecker) ownership_assoc_base_moves_value(_ flat.NodeId) bool {
	return false
}

// ownership_index_read_moves_value reports no moving index reads when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_index_read_moves_value(_ flat.NodeId) bool {
	return false
}

// ownership_sum_read_moves_value reports no consumed sum reads without ownership checking.
pub fn (tc &TypeChecker) ownership_sum_read_moves_value(_ flat.NodeId) bool {
	return false
}

// ownership_sum_drop_consumes_storage reports no consumed sum owners without ownership checking.
pub fn (tc &TypeChecker) ownership_sum_drop_consumes_storage(_ flat.NodeId) bool {
	return false
}

// ownership_receiver_alias_arg_is_cloned reports no receiver clone metadata when ownership is disabled.
pub fn (tc &TypeChecker) ownership_receiver_alias_arg_is_cloned(_ flat.NodeId) bool {
	return false
}

// ownership_array_free_drops_sliced_elements is available only in ownership-enabled compiler builds.
pub fn (tc &TypeChecker) ownership_array_free_drops_sliced_elements(_ flat.NodeId) bool {
	return false
}

// ownership_expr_is_borrowed_projection reports no borrowed projections when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_expr_is_borrowed_projection(_ flat.NodeId) bool {
	return false
}

// ownership_guard_copied_parts reports no copies when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_guard_copied_parts(_ flat.NodeId) []string {
	return []
}

// ownership_copies_own_clone_receiver_fields reports no implicit copies when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_copies_own_clone_receiver_fields(_ int, _ flat.NodeId, _ Type) bool {
	return false
}

// match_branch_is_checked_per_type reports no per-type drop lists when ownership checking is disabled.
pub fn (tc &TypeChecker) match_branch_is_checked_per_type(_ flat.NodeId) bool {
	return false
}

// note_generated_ownership_copy needs no clone metadata without ownership checking.
pub fn (tc &TypeChecker) note_generated_ownership_copy(_ flat.NodeId, _ flat.NodeId) {}

// note_generated_borrowed_read needs no clone metadata without ownership checking.
pub fn (tc &TypeChecker) note_generated_borrowed_read(_ flat.NodeId) {}

// ownership_param_is_generic_mut_value reports no such parameter without ownership checking.
pub fn (tc &TypeChecker) ownership_param_is_generic_mut_value(_ &flat.Node) bool { return false }

// ownership_type_can_be_copied_in_generic reports no copies without ownership checking.
pub fn (tc &TypeChecker) ownership_type_can_be_copied_in_generic(_ Type) bool { return false }

// ownership_generic_body_copies_param reports no copies without ownership checking.
pub fn (tc &TypeChecker) ownership_generic_body_copies_param(_ &flat.Node, _ Type) bool {
	return false
}

// ownership_generic_param_copies returns no copies without ownership checking.
pub fn (tc &TypeChecker) ownership_generic_param_copies(_ flat.NodeId, _ map[string]bool) map[int]bool {
	return map[int]bool{}
}

// generated_read_shares_literals reports no clone metadata without ownership checking.
pub fn (tc &TypeChecker) generated_read_shares_literals(_ flat.NodeId) bool { return false }

// note_generated_result_copy needs no clone metadata without ownership checking.
pub fn (tc &TypeChecker) note_generated_result_copy(_ flat.NodeId) {}

// ownership_note_same_type_cast records nothing when ownership is disabled.
fn (mut tc TypeChecker) ownership_note_same_type_cast(_ flat.NodeId) {}

// ownership_expr_clones_borrowed_storage reports no clone metadata when ownership is disabled.
pub fn (tc &TypeChecker) ownership_expr_clones_borrowed_storage(_ flat.NodeId) bool {
	return false
}

// ownership_guard_drops_blank_slot reports no owned blank guard slots when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_guard_drops_blank_slot(_ flat.NodeId, _ int) bool {
	return false
}

// ownership_guard_clones_slot reports no copied guard slots when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_guard_clones_slot(_ flat.NodeId, _ int) bool {
	return false
}

// ownership_guard_read_moves_value reports no moving guard reads when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_guard_read_moves_value(_ flat.NodeId) bool {
	return false
}

// ownership_assignment_reinitializes_moved_value reports no moved-value reinitialization when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_assignment_reinitializes_moved_value(_ flat.NodeId) bool {
	return false
}

// ownership_type_has_explicit_drop reports no Drop methods when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_type_has_explicit_drop(_ u32) bool {
	return false
}

// ownership_moved_paths_before_assign returns no moved projections when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_moved_paths_before_assign(_ flat.NodeId) []string {
	return []string{}
}

// ownership_fn_value_returns_owned reports no owned function-value returns when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_fn_value_returns_owned(_ flat.NodeId, _ string, _ string) bool {
	return false
}

// ownership_call_result_source_args is empty when ownership analysis is disabled.
pub fn (mut tc TypeChecker) ownership_call_result_source_args(_ flat.NodeId) []flat.NodeId {
	return []flat.NodeId{}
}

// ownership_call_result_sources is empty when ownership analysis is disabled.
pub fn (mut tc TypeChecker) ownership_call_result_sources(_ flat.NodeId) []OwnershipCallResultSource {
	return []OwnershipCallResultSource{}
}

// ownership_default_clone_missing_method reports no missing clone method when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_default_clone_missing_method(_ Type) ?string {
	return none
}

// inherit_ownership_codegen_metadata_from is a no-op when ownership checking is disabled.
pub fn (mut tc TypeChecker) inherit_ownership_codegen_metadata_from(_ &TypeChecker) {}

// ownership_sum_return_sources returns no transfer sources when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_sum_return_sources(_ string, _ flat.NodeId) []OwnershipDropEntry {
	return []OwnershipDropEntry{}
}

// ownership_sum_transfer_source returns no source when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_sum_transfer_source(_ flat.NodeId) string {
	return ''
}

// ownership_sum_heap_sources returns no promoted sum sources when ownership checking is disabled.
pub fn (tc &TypeChecker) ownership_sum_heap_sources(_ string) []OwnershipDropEntry {
	return []OwnershipDropEntry{}
}

// ownership_fresh_array_buffer requires ownership analysis.
pub fn (tc &TypeChecker) ownership_fresh_array_buffer(_ flat.NodeId, _ bool) bool {
	return false
}

// ownership_append_moved_source requires ownership analysis.
pub fn (tc &TypeChecker) ownership_append_moved_source(_ flat.NodeId) ?string {
	return none
}

// ownership_parameter_borrows_array_buffer requires ownership analysis.
pub fn (tc &TypeChecker) ownership_parameter_borrows_array_buffer(_ string, _ int, _ Type) bool {
	return false
}

// ownership_reference_parameter_borrows_temporary requires ownership analysis.
pub fn (tc &TypeChecker) ownership_reference_parameter_borrows_temporary(_ string, _ int, _ Type, _ flat.NodeId) bool {
	return false
}

// ownership_parameter_borrows_temporary requires ownership analysis.
pub fn (tc &TypeChecker) ownership_parameter_borrows_temporary(_ string, _ int, _ Type, _ flat.NodeId) bool {
	return false
}

// ownership_temporary_call_is_fresh requires ownership analysis.
pub fn (mut tc TypeChecker) ownership_temporary_call_is_fresh(_ flat.NodeId, _ OwnershipTemporaryCallSpec) bool {
	return false
}

// ownership_fresh_argument requires ownership analysis.
pub fn (mut tc TypeChecker) ownership_fresh_argument(_ flat.NodeId, _ OwnershipTemporaryCallSpec) bool {
	return false
}

// ownership_call_borrows_literal_fields requires ownership analysis.
pub fn (mut tc TypeChecker) ownership_call_borrows_literal_fields(_ flat.NodeId, _ string, _ int, _ Type) bool {
	return false
}

// ownership_method_returns_receiver requires ownership analysis.
pub fn (tc &TypeChecker) ownership_method_returns_receiver(_ string) bool {
	return false
}

// ownership_struct_literal_fresh_fields requires ownership analysis.
pub fn (mut tc TypeChecker) ownership_struct_literal_fresh_fields(_ flat.NodeId) []string {
	return []string{}
}

// ownership_struct_literal_shallow_fields requires ownership analysis.
pub fn (mut tc TypeChecker) ownership_struct_literal_shallow_fields(_ flat.NodeId) []string {
	return []string{}
}

// ownership_independent_literal requires ownership analysis.
pub fn (mut tc TypeChecker) ownership_independent_literal(_ flat.NodeId, _ u32) bool {
	return false
}

// ownership_call_literal_borrows_elements requires ownership analysis.
pub fn (tc &TypeChecker) ownership_call_literal_borrows_elements(_ flat.NodeId, _ Type) bool {
	return false
}

// ownership_call_array_literal_borrows_elements requires ownership analysis.
pub fn (tc &TypeChecker) ownership_call_array_literal_borrows_elements(_ flat.NodeId, _ Type) bool {
	return false
}

// ownership_lowered_string_is_fresh requires ownership analysis.
pub fn (tc &TypeChecker) ownership_lowered_string_is_fresh(_ string) bool {
	return false
}

// ownership_mapped_value_is_fresh requires ownership analysis.
pub fn (mut tc TypeChecker) ownership_mapped_value_is_fresh(_ flat.NodeId, _ u32) bool {
	return false
}

// ownership_discarded_call_is_owned requires ownership analysis.
pub fn (tc &TypeChecker) ownership_discarded_call_is_owned(_ flat.NodeId, _ string) bool {
	return false
}

// ownership_collect_fresh_errors requires ownership analysis.
pub fn (mut tc TypeChecker) ownership_collect_fresh_errors(_ flat.NodeId) {}

// ownership_finish_fresh_errors requires ownership analysis.
pub fn (mut tc TypeChecker) ownership_finish_fresh_errors() {}

// adopt_fresh_errors_from requires ownership analysis.
pub fn (mut tc TypeChecker) adopt_fresh_errors_from(_ &TypeChecker) {}

// ownership_fresh_errors_ready requires ownership analysis.
pub fn (tc &TypeChecker) ownership_fresh_errors_ready() bool {
	return true
}

fn (mut tc TypeChecker) ownership_note_called_value(_ flat.NodeId) {}

// ownership_fn_value_returns_fresh_errors requires ownership analysis.
pub fn (tc &TypeChecker) ownership_fn_value_returns_fresh_errors(_ Type) bool {
	return false
}

// ownership_call_returns_fresh_errors requires ownership analysis.
pub fn (tc &TypeChecker) ownership_call_returns_fresh_errors(_ flat.NodeId) bool {
	return false
}

// ownership_fresh_operator_result requires ownership analysis.
pub fn (tc &TypeChecker) ownership_fresh_operator_result(_ flat.NodeId) bool {
	return false
}

// ownership_temporary_projection_root requires ownership analysis.
pub fn (mut tc TypeChecker) ownership_temporary_projection_root(_ flat.NodeId, _ OwnershipTemporaryCallSpec) ?flat.NodeId {
	return none
}

// ownership_independent_call_result requires ownership analysis.
pub fn (mut tc TypeChecker) ownership_independent_call_result(_ flat.NodeId) bool {
	return false
}

// ownership_expr_is_owned_string_range requires ownership analysis.
pub fn (tc &TypeChecker) ownership_expr_is_owned_string_range(_ flat.NodeId) bool {
	return false
}

// ownership_decl_returns_fresh_errors requires ownership analysis.
pub fn (tc &TypeChecker) ownership_decl_returns_fresh_errors(_ int) bool {
	return false
}
