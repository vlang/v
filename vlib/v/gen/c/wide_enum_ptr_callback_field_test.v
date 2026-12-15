module c

import v.flat
import v.types
import strings

// A pointer-to-callback field and the callback value stored in it must share
// one fn-pointer typedef. For a backed enum parameter the two spellings differ:
// TypeChecker.c_type says `int`, while fn_ptr_type_key keeps the wide enum.
fn test_wide_enum_ptr_callback_fields_use_the_wide_typedef() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.cur_module = 'main'
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.register_enum_backing_info(flat.source_type_id('Wide'), flat.source_type_id('u64'))
	wide := types.Type(types.Enum{ name_id: flat.source_type_id('Wide') })
	callback := types.FnType{
		params:      [types.FnParam{ typ: wide }]
		return_type: types.Type(types.u64_)
	}
	hook_alias := types.Type(types.Alias{
		name_id:   flat.source_type_id('Hook')
		base_type: callback
	})
	hook_ptr := types.Type(types.Pointer{ base_type: hook_alias })
	field := types.StructField{ name: 'hook', typ: hook_ptr }
	wide_key := g.fn_ptr_type_key(callback)
	narrow_key := g.tc.c_type(hook_alias)
	assert wide_key != narrow_key, '${wide_key} == ${narrow_key}'

	g.used_fn_ptr_types.clear()
	soa_ct := g.soa_field_c_type(flat.source_type_id('Holder'), field)
	assert wide_key in g.used_fn_ptr_types, 'SoA field used ${narrow_key}: ${soa_ct}'
	assert narrow_key !in g.used_fn_ptr_types, 'SoA field used ${narrow_key}: ${soa_ct}'
	soa_name := g.fn_ptr_types[wide_key]
	assert soa_ct == '${soa_name}*', soa_ct

	g.used_fn_ptr_types.clear()
	g.sb = strings.new_builder(64)
	g.write_struct_field('Holder', field)
	struct_ct := g.sb.str()
	assert wide_key in g.used_fn_ptr_types, 'struct field used ${narrow_key}: ${struct_ct}'
	assert narrow_key !in g.used_fn_ptr_types, 'struct field used ${narrow_key}: ${struct_ct}'
	struct_name := g.fn_ptr_types[wide_key]
	assert struct_ct == '\t${struct_name}* hook;\n', struct_ct
}
