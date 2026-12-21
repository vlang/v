module c

import v.flat
import v.types

fn test_struct_named_c_does_not_use_native_free_as_a_destructor() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.autofree_mode = true
	tc.cur_module = 'main'
	c_name := flat.source_type_id('C')
	tc.structs[c_name] = [
		types.StructField{
			name: 'n'
			typ:  tc.parse_type(flat.source_type_string)
		},
	]
	tc.type_aliases.set_id(flat.source_type_id('Cs'), flat.source_type_id('[]C'))
	tc.fn_ret_types['C.free'] = types.Type(types.void_)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	assert g.ownership_struct_destructor_method(c_name) == ''
	for spelling in ['[]C', 'Cs'] {
		generated := g.ownership_drop_value_to_string(tc.parse_type(flat.source_type_id(spelling)), 'items')
		assert generated.contains('string__free('), generated
		assert generated.contains('array__free('), generated
		assert !generated.contains('main__C_free('), generated
	}
}

fn test_struct_named_c_keeps_an_explicit_v_destructor() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.autofree_mode = true
	tc.fn_ret_types['C.free'] = types.Type(types.void_)
	tc.v_fn_semantic_names['C.free'] = true
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	assert g.ownership_struct_destructor_method(flat.source_type_id('C')) == 'C.free'
}
