module transform

import v.flat
import v.types

fn test_implicit_err_scope_undo_mark_restores_bindings() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.interface_names[flat.source_type_id('IError')] = true
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	for i in 0 .. 200 {
		t.set_var_type('v${i}', flat.source_type_int)
	}
	t.set_var_type('err', flat.source_type_id('&string'))
	before := t.var_types.clone()
	scope := t.enter_implicit_err_scope(true)
	assert t.var_type_undo_active
	assert t.node_type(t.make_ident('err')) == flat.source_type_id('IError')
	// Rebinding `err` and declaring a body local are both undone at scope exit.
	t.set_var_type('err', flat.source_type_string)
	t.set_var_type('local', flat.source_type_int)
	t.leave_implicit_err_scope(scope)
	assert !t.var_type_undo_active
	assert t.var_types.len == before.len
	for i, binding in before {
		assert t.var_types[i].name == binding.name
		assert t.var_types[i].typ == binding.typ
		assert t.var_types[i].is_implicit_err == binding.is_implicit_err
	}
}
