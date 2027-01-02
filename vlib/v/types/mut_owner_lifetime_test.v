module types

import v.flat

fn test_mut_owner_lvalue_match_rejects_reused_scope_lifetime() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	mut block := new_scope(tc.file_scope)
	tc.cur_scope = block

	// Record a mutable local binding in the block scope.
	local_owner := block.insert_with_owner_id(flat.source_type_id('value'), 'value', builtin_int_type)
	tc.fn_context.mut_local_owners['value'] = local_owner
	assert tc.mut_param_binding_matches_lvalue('value')

	// Resetting the pooled scope advances lifetime; a new binding at the same
	// scope pointer and slot index must not inherit mutability.
	block.reset(tc.file_scope)
	reused := block.insert_with_owner_id(flat.source_type_id('value'), 'value', builtin_int_type)
	assert voidptr(reused.scope) == voidptr(local_owner.scope)
	assert reused.index == local_owner.index
	assert reused.lifetime != local_owner.lifetime
	assert !tc.mut_param_binding_matches_lvalue('value')

	// Same lifetime check applies to mut_param_owners and mut_value_param_binding_matches_lvalue.
	param_node := a.add_node(flat.Node{ kind: .param, value: 'value' })
	start := a.begin_children()
	a.add_child(param_node)
	fn_node := a.add_node(flat.Node{
		kind:           .fn_decl
		children_start: start
		children_count: 1
	})
	tc.fn_context.node_id = int(fn_node)
	tc.fn_context.mut_local_owners.clear()
	tc.fn_context.mut_param_owners['value'] = local_owner
	assert !tc.mut_param_binding_matches_lvalue('value')
	assert !tc.mut_value_param_binding_matches_lvalue('value')

	tc.fn_context.mut_param_owners['value'] = reused
	assert tc.mut_param_binding_matches_lvalue('value')
	assert tc.mut_value_param_binding_matches_lvalue('value')
	assert tc.errors.len == 0, tc.errors.str()
}
