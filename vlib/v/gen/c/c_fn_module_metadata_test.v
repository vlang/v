module c

import v.flat
import v.token
import v.types

fn test_c_fn_call_metadata_is_module_scoped() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	fixed_params := [types.Type(types.int_), types.Type(types.int_), types.Type(types.int_)]
	variadic_params := [types.Type(types.int_), types.Type(types.int_), types.Type(types.u64_)]
	tc.c_fn_module_ret_types['fixed\x01C.probe'] = types.Type(types.int_)
	tc.c_fn_module_param_types['fixed\x01C.probe'] = fixed_params
	tc.c_fn_module_variadic['fixed\x01C.probe'] = false
	tc.c_fn_module_ret_types['variadic\x01C.probe'] = types.Type(types.int_)
	tc.c_fn_module_param_types['variadic\x01C.probe'] = variadic_params
	tc.c_fn_module_variadic['variadic\x01C.probe'] = true
	tc.c_fn_abi_variadic_prefixes['C.probe'] = 2
	// Simulate the program-wide compatibility metadata having retained the other view.
	tc.fn_param_types['C.probe'] = variadic_params
	tc.c_variadic_fns['C.probe'] = true
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc

	tc.cur_module = 'fixed'
	assert g.param_types_for('C.probe', 'probe') == fixed_params
	assert !(g.module_c_fn_variadic('C.probe', 'probe') or { true })
	assert g.c_fn_abi_variadic_prefix('C.probe', 'probe', fixed_params) == 2

	tc.fn_param_types['C.probe'] = fixed_params
	tc.c_variadic_fns['C.probe'] = false
	tc.cur_module = 'variadic'
	assert g.param_types_for('C.probe', 'probe') == variadic_params
	assert g.module_c_fn_variadic('C.probe', 'probe') or { false }
	assert g.c_fn_abi_variadic_prefix('C.probe', 'probe', variadic_params) == 2
}

fn test_selector_base_uses_current_module_identity_before_imports() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.tc = &tc
	tc.cur_file = 'source.v'
	tc.file_imports['source.v\nmain'] = 'elsewhere.main'
	assert g.selector_base_module('main') or { '' } == 'main'
	tc.cur_module = 'a.types'
	tc.file_imports['source.v\ntypes'] = 'elsewhere.types'
	assert g.selector_base_module('types') or { '' } == 'a.types'
	assert g.selector_base_module('a.types') or { '' } == 'a.types'
}

fn test_an_import_of_the_name_of_the_module_is_used_for_the_members_that_it_has() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	mut files := token.FileSet.new()
	a.source_files[1] = files.add_file('source.v', 1)
	a.source_files[2] = files.add_file('default.v', 1)
	here := &flat.Node{
		pos: token.new_pos(1, 0)
	}
	copied := &flat.Node{
		pos: token.new_pos(2, 0)
	}
	tc.cur_file = 'source.v'
	tc.file_imports['source.v\nzone'] = 'lib.zone'
	g.const_vals['lib.zone.both'] = flat.NodeId(1)
	tc.fn_ret_types['lib.zone.imported'] = types.Type(types.int_)
	for current in ['zone', 'lib.app.zone'] {
		tc.cur_module = current
		g.const_vals['${current}.both'] = flat.NodeId(1)
		g.const_vals['${current}.own_const'] = flat.NodeId(1)
		tc.fn_ret_types['${current}.own_fn'] = types.Type(types.int_)
		tc.enum_names[flat.source_type_id('${current}.OwnEnum')] = true
		for member in ['both', 'imported', 'unknown'] {
			assert g.selector_base_module_for_member('zone', member, here) or { '' } == 'lib.zone', '${current} ${member}'
		}
		for member in ['own_const', 'own_fn', 'OwnEnum'] {
			assert g.selector_base_module_for_member('zone', member, here) or { '' } == current, '${current} ${member}'
		}
		assert g.current_module_selector_const_name('zone', 'own_const', here) or { '' } == '${current}.own_const'
		assert g.current_module_selector_const_name('zone', 'both', here) == none
		// The file `default.v` does not have the import: `zone` is its own module.
		tc.file_modules['default.v'] = current
		for member in ['both', 'own_const', 'own_fn', 'OwnEnum'] {
			assert g.selector_base_module_for_member('zone', member, copied) or { '' } == current, '${current} ${member}'
		}
		assert g.current_module_selector_const_name('zone', 'both', copied) or { '' } == '${current}.both'
	}
}
