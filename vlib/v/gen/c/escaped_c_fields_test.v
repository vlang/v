module c

import v.flat
import v.types

fn escaped_c_field_test_node(mut a flat.FlatAst, kind flat.NodeKind, value string, children []flat.NodeId) flat.NodeId {
	start := a.children.len
	a.children << children
	return a.add_node(flat.Node{
		kind:           kind
		value:          value
		children_start: i32(start)
		children_count: flat.child_count(children.len)
	})
}

fn test_escaped_c_field_names_follow_the_resolved_owner() {
	g := FlatGen.new()
	c_struct := types.Type(types.Struct{ name_id: flat.source_type_id('C.EscapedFields') })
	alias := types.Type(types.Alias{ name_id: flat.source_type_id('Fields'), base_type: types.new_type_reference(c_struct) })
	pointer := types.Type(types.Pointer{ base_type: types.new_type_reference(alias) })
	pointer_alias := types.Type(types.Alias{ name_id: flat.source_type_id('FieldsPtr'), base_type: types.new_type_reference(pointer) })
	for owner in [c_struct, alias, pointer, pointer_alias] {
		assert g.field_c_name(owner, '@type') == 'type'
		assert g.field_c_name(owner, '@module') == 'module'
		assert g.field_c_name(owner, '@select') == 'select'
		assert g.field_c_name(owner, '_v_type') == '_v_type'
		assert g.field_c_name(owner, 'type') == 'type'
		for field in ['index', 'select', 'malloc', 'exit', 'byte', 'int_str', 'v_index', 'complex'] {
			assert g.field_c_name(owner, field) == field
		}
	}
}

fn test_escaped_v_field_names_keep_their_existing_spelling() {
	g := FlatGen.new()
	v_struct := types.Type(types.Struct{ name_id: flat.source_type_id('EscapedFields') })
	alias := types.Type(types.Alias{ name_id: flat.source_type_id('Fields'), base_type: types.new_type_reference(v_struct) })
	pointer := types.Type(types.Pointer{ base_type: types.new_type_reference(alias) })
	for owner in [v_struct, alias, pointer] {
		for field in ['@type', '@struct', '@select', '_v_type', 'type', 'index', 'select', 'malloc',
			'exit', 'byte', 'int_str', 'complex'] {
			assert g.field_c_name(owner, field) == c_name(field)
		}
	}
}

fn test_escaped_c_initializer_field_names_resolve_aliases() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('C.EscapedFields')] = []types.StructField{}
	tc.structs[flat.source_type_id('EscapedFields')] = []types.StructField{}
	tc.type_aliases.set_id(flat.source_type_id('Fields'), flat.source_type_id('C.EscapedFields'))
	tc.type_alias_modules[flat.source_type_id('Fields')] = 'main'
	tc.cur_module = 'main'
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	assert g.init_field_c_name(flat.source_type_id('C.EscapedFields'), '@type') == 'type'
	assert g.init_field_c_name(flat.source_type_id('Fields'), '@type') == 'type'
	assert g.init_field_c_name(flat.source_type_id('EscapedFields'), '@type') == '_v_type'
	assert g.init_field_c_name(flat.source_type_id('EscapedFields'), '@struct') == '_v_struct'
	for field in ['index', 'select', 'malloc', 'exit', 'byte', 'int_str', 'v_index', 'complex'] {
		assert g.init_field_c_name(flat.source_type_id('C.EscapedFields'), field) == field
		assert g.init_field_c_name(flat.source_type_id('Fields'), field) == field
		assert g.init_field_c_name(flat.source_type_id('EscapedFields'), field) == c_name(field)
	}
}

fn test_sizeof_c_field_names_follow_alias_pointer_owners() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('C.Record')] = [types.StructField{ name: 'index', typ: types.Type(types.u64_) }]
	tc.structs[flat.source_type_id('Record')] = tc.structs[flat.source_type_id('C.Record')]
	tc.type_aliases.set_id(flat.source_type_id('RecordAlias'), flat.source_type_id('C.Record'))
	tc.type_aliases.set_id(flat.source_type_id('RecordPointer'), flat.source_type_id('&RecordAlias'))
	tc.type_alias_modules[flat.source_type_id('RecordAlias')] = 'main'
	tc.type_alias_modules[flat.source_type_id('RecordPointer')] = 'main'
	tc.cur_module = 'main'
	tc.push_scope()
	tc.cur_scope.insert_id(flat.source_type_id('record'), 'record', tc.parse_type(flat.source_type_id('RecordAlias')))
	tc.cur_scope.insert_id(flat.source_type_id('pointer'), 'pointer', tc.parse_type(flat.source_type_id('RecordPointer')))
	tc.cur_scope.insert_id(flat.source_type_id('value'), 'value', tc.parse_type(flat.source_type_id('Record')))
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	assert g.sizeof_selector_target('record', ['index']) == 'record.index'
	assert g.sizeof_selector_target('pointer', ['index']) == 'pointer->index'
	assert g.sizeof_selector_target('value', ['index']) == 'value.v_index'
	tc.pop_scope()
}

fn test_escaped_c_callback_selector_assignment_keeps_c_abi_adapter() {
	for owner_name in ['C.CallbackHolder', 'CallbackAlias', 'CallbackPointerAlias'] {
		mut a := flat.FlatAst.new()
		mut tc := types.TypeChecker.new(&a)
		callback_type := types.Type(tc.fn_type([types.Type(types.int_)], &types.Type(types.int_), []bool{}))
		tc.cur_module = 'main'
		tc.structs[flat.source_type_id('C.CallbackHolder')] = [types.StructField{ name: 'type', typ: callback_type, is_mut: true }]
		tc.type_aliases.set_id(flat.source_type_id('CallbackAlias'), flat.source_type_id('C.CallbackHolder'))
		tc.type_aliases.set_id(flat.source_type_id('CallbackPointerAlias'), flat.source_type_id('&CallbackAlias'))
		tc.type_alias_modules[flat.source_type_id('CallbackAlias')] = 'main'
		tc.type_alias_modules[flat.source_type_id('CallbackPointerAlias')] = 'main'
		tc.struct_field_c_abi_fns[flat.source_type_id('C.CallbackHolder')]['type'] = 'fn_ptr:int|int'
		tc.fn_param_types['callback'] = [types.Type(types.int_)]
		tc.fn_ret_types['callback'] = types.Type(types.int_)
		tc.push_scope()
		tc.cur_scope.insert_id(flat.source_type_id('holder'), 'holder', tc.parse_type(flat.source_type_id(owner_name)))
		mut g := FlatGen.new()
		g.a = &a
		g.tc = &tc
		base := escaped_c_field_test_node(mut a, .ident, 'holder', [])
		lhs := escaped_c_field_test_node(mut a, .selector, '@type', [base])
		rhs := escaped_c_field_test_node(mut a, .ident, 'callback', [])
		assert g.assign_lhs_c_abi_fn_ptr_type(lhs) or { '' } == 'fn_ptr:int|int', owner_name
		start := a.children.len
		a.children << [lhs, rhs]
		g.gen_assign(flat.Node{
			kind:           .assign
			op:             .assign
			children_start: i32(start)
			children_count: 2
		})
		generated := g.sb.str()
		assert generated.contains('type = callback_callback_adapter_'), generated
		assert !generated.contains('_v_type'), generated
		tc.pop_scope()
	}
}

fn test_c_callback_metadata_fallback_keeps_v_field_identity() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('Holder')] = []types.StructField{}
	tc.structs[flat.source_type_id('C.Holder')] = []types.StructField{}
	tc.struct_field_c_abi_fns[flat.source_type_id('Holder')]['type'] = 'fn_ptr:int|int'
	tc.struct_field_c_abi_fns[flat.source_type_id('C.Holder')]['type'] = 'fn_ptr:int|int'
	tc.struct_field_c_abi_fns[flat.source_type_id('C.Holder')]['@type'] = 'fn_ptr:int|void*'
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	assert g.struct_field_c_abi_fn_ptr_type(flat.source_type_id('Holder'), '@type') == none
	assert g.struct_field_c_abi_fn_ptr_type(flat.source_type_id('C.Holder'), '@type') or { '' } == 'fn_ptr:int|void*'
}
