module types

import v.flat

// meta_comptime_branch selects a deferred compile-time branch using the ordinary
// checker's type rules, after generic functions have concrete instances.
pub fn (tc &TypeChecker) meta_comptime_branch(id flat.NodeId, module_name string, file_name string) ?int {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind != .comptime_if {
		return none
	}
	view := if tc.cur_module == module_name && tc.cur_file == file_name {
		tc
	} else {
		tc.fork_type_parse_view(file_name, module_name)
	}
	take_then := view.comptime_type_condition_value(node.value) or { return none }
	return if take_then { 0 } else { 1 }
}

// meta_is_generic_template distinguishes templates from concrete one-letter
// structs and aliases using the ordinary checker's declaration-aware test.
pub fn (tc &TypeChecker) meta_is_generic_template(id flat.NodeId, module_name string,
	file_name string) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind != .fn_decl {
		return false
	}
	for parameter in node.generic_params() {
		if !parameter.starts_with('^') {
			return true
		}
	}
	view := if tc.cur_module == module_name && tc.cur_file == file_name {
		tc
	} else {
		tc.fork_type_parse_view(file_name, module_name)
	}
	if view.type_text_has_generic_placeholder(node.source_value_id())
		|| view.type_text_has_generic_placeholder(node.typ) {
		return true
	}
	for i in 0 .. node.children_count {
		child := tc.a.child_node(node, i)
		if child.kind == .param && view.type_text_has_generic_placeholder(child.typ) {
			return true
		}
	}
	return false
}
